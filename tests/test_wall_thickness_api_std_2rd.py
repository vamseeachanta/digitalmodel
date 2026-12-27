# ABOUTME: Tests for API STD 2RD riser wall thickness design code strategy
# ABOUTME: Burst, collapse checks, thin-wall plastic moment, Method 1/2 envelopes

import math

import pytest

from digitalmodel.structural.analysis.wall_thickness import (
    DesignCode,
    DesignFactors,
    DesignLoads,
    PipeGeometry,
    PipeMaterial,
    WallThicknessAnalyzer,
)
from digitalmodel.structural.analysis.wall_thickness_codes import CODE_REGISTRY
from digitalmodel.structural.analysis.wall_thickness_codes.api_std_2rd import (
    ApiStd2rdStrategy,
)
from digitalmodel.structural.analysis.wall_thickness_mt_report import (
    _trace_envelope_method1,
    _trace_envelope_method2,
    generate_mt_report,
)


@pytest.fixture
def geometry():
    return PipeGeometry(
        outer_diameter=0.27305,
        wall_thickness=0.02144,
        corrosion_allowance=0.001,
    )


@pytest.fixture
def material():
    return PipeMaterial(grade="X65", smys=448e6, smts=531e6)


@pytest.fixture
def loads():
    return DesignLoads(
        internal_pressure=20e6,
        external_pressure=10e6,
    )


@pytest.fixture
def factors():
    return DesignFactors()


@pytest.fixture
def strategy():
    return ApiStd2rdStrategy()


def test_registry_contains_api_std_2rd():
    """API STD 2RD strategy is auto-registered in CODE_REGISTRY."""
    assert DesignCode.API_STD_2RD in CODE_REGISTRY
    assert CODE_REGISTRY[DesignCode.API_STD_2RD] is ApiStd2rdStrategy


def test_burst_utilisation_reasonable(strategy, geometry, material, loads, factors):
    """Burst utilisation is positive and < 1.0 for standard riser pipe."""
    results = strategy.run_checks(geometry, material, loads, factors)
    util, details = results["burst"]
    assert 0 < util < 1.0
    assert details["f_d"] == 0.80
    assert details["p_b"] > 0


def test_collapse_utilisation_reasonable(strategy, geometry, material, loads, factors):
    """Collapse utilisation is positive and < 1.0 for standard riser pipe."""
    results = strategy.run_checks(geometry, material, loads, factors)
    util, details = results["collapse"]
    assert 0 < util < 1.0
    assert details["f_c"] == 0.60


def test_combined_external_pressure_with_tension(strategy, factors):
    geometry = PipeGeometry(outer_diameter=0.5, wall_thickness=0.020)
    material = PipeMaterial(grade="X65", smys=450e6, smts=530e6)
    loads = DesignLoads(external_pressure=12e6, effective_tension=8.82e6)
    results = strategy.run_checks(geometry, material, loads, factors)

    assert results["collapse"][0] < 1.0
    assert results["combined"][0] == pytest.approx(1.085, abs=0.0005)
    tensions, moments = method1_trace(
        strategy, geometry, material, loads, loads.effective_tension, loads.effective_tension,
    )
    assert (tensions, moments) == ([], [])


@pytest.mark.parametrize("external", [12e6, 20e6])
def test_report_method1_intercepts(strategy, external, monkeypatch):
    from plotly.graph_objects import Figure

    geometry = PipeGeometry(outer_diameter=0.5, wall_thickness=0.020)
    material = PipeMaterial(grade="X65", smys=450e6, smts=530e6)
    method1 = {}

    def capture(figure, **kwargs):
        for trace in figure.data:
            if trace.name and "Method 1" in trace.name:
                method1[trace.name.split(" (")[0]] = trace
        return ""

    monkeypatch.setattr(Figure, "to_html", capture)
    generate_mt_report(geometry, material, 0.0, external, DesignCode.API_STD_2RD)
    # The chart axis is wall tension: T_w = T_e - p_e x pi/4 x 0.5^2.
    # At 12 MPa the thrust is -2356.194 kN; at 20 MPa, -3926.991 kN.
    thrust = -external * math.pi / 4 * 0.5**2 / 1e3
    for trace in method1.values():
        trace.x = [x - thrust for x in trace.x]
    if external == 12e6:
        # Independent hand check, in kN and kN*m at the chart's precision.
        for name in ("SLS", "ULS"):
            trace = method1[name]
            assert (min(trace.x), max(trace.x)) == pytest.approx((-8132.0, 8132.0), abs=0.5)
            assert max(trace.y) == pytest.approx(975.8, abs=0.05)
    for name, factor in [("SLS", 0.8), ("ULS", 0.8), ("ALS", 1.0)]:
        pressure_only = DesignLoads(external_pressure=external)
        util, details = strategy._check_combined(geometry, material, pressure_only, f_d=factor)
        if util > 1.0:
            assert name not in method1
            continue
        trace = method1[name]
        t_limit = details["yield_tension"] * details["f_d_corrected"] / 1e3
        m_limit = details["yield_moment"] * details["f_d_corrected"] / 1e3
        assert (min(trace.x), max(trace.x)) == pytest.approx((-t_limit, t_limit))
        points = list(zip(trace.x, trace.y, strict=True))
        assert max(m for t, m in points if t == 0.0) == pytest.approx(m_limit)
        assert all(m == 0.0 for t, m in points if abs(t) == max(trace.x))
        for t, m in points:
            point = DesignLoads(
                external_pressure=external, effective_tension=t * 1e3, bending_moment=m * 1e3,
            )
            util, _ = strategy._check_combined(geometry, material, point, f_d=factor)
            assert util == pytest.approx(1.0)


def method1_trace(strategy, geometry, material, loads, t_min, t_max):
    return _trace_envelope_method1(
        strategy, geometry, material, loads, strategy.COMBINED_DESIGN_FACTOR,
        t_min, t_max, n_points=2,
    )


@pytest.mark.parametrize("internal,external", [(20e6, 10e6), (0.0, 12e6), (10e6, 10e6), (0.0, 0.0)])
def test_method1_envelope_boundary(strategy, geometry, material, factors, internal, external):
    loads = DesignLoads(internal_pressure=internal, external_pressure=external)
    utilisation, details = strategy.run_checks(geometry, material, loads, factors)["combined"]
    assert utilisation == 0.0
    half_yield = details["yield_tension"] / 2
    tensions, moments = method1_trace(strategy, geometry, material, loads, -half_yield, half_yield)
    assert tensions == [-half_yield, 0.0, half_yield]
    assert min(moments) > 0.0
    if internal == external:
        assert moments[1] == pytest.approx(details["yield_moment"] * details["f_d"], rel=1e-10)
    for tension, moment in zip(tensions, moments, strict=True):
        point = DesignLoads(internal, external, bending_moment=moment, effective_tension=tension)
        utilisation, _ = strategy.run_checks(geometry, material, point, factors)["combined"]
        assert utilisation == pytest.approx(1.0, rel=1e-10)


@pytest.mark.parametrize("field,check,capacity", [
    ("internal_pressure", "burst", "p_b"), ("external_pressure", "collapse", "p_c"),
])
def test_method1_chart_pressure_limit(strategy, geometry, material, factors, field, check, capacity):
    results = strategy.run_checks(geometry, material, DesignLoads(), factors)
    limit = strategy.COMBINED_DESIGN_FACTOR * results[check][1][capacity]
    for pressure in (math.nextafter(limit, 0.0), limit, math.nextafter(limit, math.inf)):
        loads = DesignLoads(**{field: pressure})
        tensions, moments = method1_trace(strategy, geometry, material, loads, 0.0, 0.0)
        if pressure < limit:
            assert moments[0] > 0.0
            loads.bending_moment = moments[0]
            expected = 1.0
        elif pressure == limit:
            assert set(tensions) == {0.0}
            assert moments[0] == 0.0
            expected = 0.0
        else:
            assert (tensions, moments) == ([], [])
            expected = math.inf
        util, _ = strategy.run_checks(geometry, material, loads, factors)["combined"]
        assert util == pytest.approx(expected, rel=1e-10)


@pytest.mark.parametrize("value", [math.nan, math.inf, -math.inf])
@pytest.mark.parametrize("field", ["internal_pressure", "external_pressure", "effective_tension", "bending_moment"])
def test_method1_check_nonfinite(geometry, material, factors, field, value):
    loads = DesignLoads()
    setattr(loads, field, value)  # bypass DesignLoads construction check; the strategy must refuse it too
    with pytest.raises(ValueError, match=field):
        WallThicknessAnalyzer(geometry, material, loads, factors, DesignCode.API_STD_2RD).perform_analysis()


@pytest.mark.parametrize("field", ["internal_pressure", "external_pressure", "T_neg", "T_pos"])
def test_method1_chart_nan(strategy, geometry, material, field):
    loads = DesignLoads()
    if field.endswith("pressure"):
        setattr(loads, field, math.nan)  # bypass DesignLoads construction check
    t_min = math.nan if field == "T_neg" else 0.0
    t_max = math.nan if field == "T_pos" else 0.0
    with pytest.raises(ValueError, match=field):
        method1_trace(strategy, geometry, material, loads, t_min, t_max)


@pytest.mark.parametrize("internal, external", [(60e6, 0.0), (0.0, 60e6), (0.0, 25e6)])
def test_combined_pressure_alone_exceeds_domain(strategy, factors, internal, external):
    geometry = PipeGeometry(outer_diameter=0.5, wall_thickness=0.020)
    material = PipeMaterial(grade="X65", smys=450e6, smts=530e6)
    loads = DesignLoads(internal_pressure=internal, external_pressure=external)
    utilisation, details = strategy.run_checks(geometry, material, loads, factors)["combined"]

    assert abs(details["pressure_ratio"]) > details["f_d"]
    assert details["f_d_corrected"] == 0.0
    assert utilisation == details["utilisation"] == math.inf


def test_combined_pressure_limit(strategy, geometry, material, factors):
    results = strategy.run_checks(geometry, material, DesignLoads(), factors)
    pressure_limit = results["burst"][1]["p_b_design"]

    def combined(pressure, tension=0.0):
        loads = DesignLoads(internal_pressure=pressure, effective_tension=tension)
        return strategy.run_checks(geometry, material, loads, factors)["combined"][0]

    assert math.isfinite(combined(math.nextafter(pressure_limit, 0.0), tension=1.0))
    assert combined(pressure_limit) <= 1.0
    assert combined(pressure_limit, tension=1.0) == math.inf
    assert combined(math.nextafter(pressure_limit, math.inf)) == math.inf


def test_plastic_moment_thin_wall(strategy, geometry, material):
    """API STD 2RD uses thin-wall plastic moment: M_p = (4/pi) * M_y."""
    D = geometry.outer_diameter
    t = geometry.wall_thickness
    smys = material.smys

    # Expected: M_y = (pi/4) * SMYS * (D-t)^2 * t, M_p = (4/pi) * M_y
    M_y = (math.pi / 4) * smys * (D - t) ** 2 * t
    M_p_expected = (4 / math.pi) * M_y

    M_p_actual = strategy.compute_plastic_moment(geometry, material)
    assert M_p_actual == pytest.approx(M_p_expected, rel=1e-10)

    # Also verify M_p = SMYS * (D-t)^2 * t (simplified form)
    M_p_simplified = smys * (D - t) ** 2 * t
    assert M_p_actual == pytest.approx(M_p_simplified, rel=1e-10)


def test_plastic_tension_matches_area_times_smys(strategy, geometry, material):
    """Plastic tension = A * SMYS for all API codes."""
    D = geometry.outer_diameter
    t = geometry.wall_thickness
    d_i = D - 2 * t
    A = math.pi / 4 * (D**2 - d_i**2)
    T_y_expected = A * material.smys

    T_y_actual = strategy.compute_plastic_tension(geometry, material)
    assert T_y_actual == pytest.approx(T_y_expected, rel=1e-10)


def test_method1_linear_envelope_shape(strategy, geometry, material):
    """Method 1 envelope decreases linearly from M_y at T=0 to 0 at T limit."""
    T_y = strategy.compute_plastic_tension(geometry, material)
    T_vals, M_vals = _trace_envelope_method1(
        strategy, geometry, material, DesignLoads(internal_pressure=10e6),
        strategy.COMBINED_DESIGN_FACTOR, -T_y, T_y, n_points=100,
    )

    # At T=0 (middle of range), M should be maximum
    mid_idx = len(T_vals) // 2
    M_at_zero = M_vals[mid_idx]
    assert M_at_zero > 0

    # M should decrease as |T| increases from center
    # Check right half: M decreases monotonically
    right_half = M_vals[mid_idx:]
    for i in range(len(right_half) - 1):
        assert right_half[i + 1] <= right_half[i] + 1e-3


def test_method2_cosine_envelope_shape(geometry, material):
    """Method 2 envelope follows cosine shape from M_p at T=0 to 0 at T limit."""
    D = geometry.outer_diameter
    t = geometry.wall_thickness
    d_i = D - 2 * t
    smys = material.smys
    smts = material.smts
    A = math.pi / 4 * (D**2 - d_i**2)
    T_y = A * smys
    M_y = (math.pi / 4) * smys * (D - t) ** 2 * t
    M_p = (4 / math.pi) * M_y

    p_net = 10e6
    f_d = 0.80

    T_vals, M_vals = _trace_envelope_method2(
        D, t, A, smys, smts, f_d, p_net,
        -T_y, T_y, M_p, T_y, n_points=100,
    )

    # At T=0, M should be close to M_p * F_d_corr
    mid_idx = len(T_vals) // 2
    M_at_zero = M_vals[mid_idx]
    assert M_at_zero > 0

    # M should decrease as |T| increases
    right_half = M_vals[mid_idx:]
    for i in range(len(right_half) - 1):
        assert right_half[i + 1] <= right_half[i] + 1e-3


def test_method2_contains_method1(strategy, geometry, material):
    """Method 2 (cosine) envelope >= Method 1 (linear) at all T values.

    The cosine interaction is less conservative than linear for all
    non-boundary points.
    """
    D = geometry.outer_diameter
    t = geometry.wall_thickness
    d_i = D - 2 * t
    smys = material.smys
    smts = material.smts
    A = math.pi / 4 * (D**2 - d_i**2)
    T_y = A * smys
    M_y = (math.pi / 4) * smys * (D - t) ** 2 * t
    M_p = (4 / math.pi) * M_y

    p_net = 10e6
    f_d = 0.80

    T_vals_m1, M_vals_m1 = _trace_envelope_method1(
        strategy, geometry, material, DesignLoads(internal_pressure=p_net),
        f_d, -T_y, T_y, n_points=200,
    )
    T_vals_m2, M_vals_m2 = _trace_envelope_method2(
        D, t, A, smys, smts, f_d, p_net,
        T_vals_m1[0], T_vals_m1[-1], M_p, T_y, n_points=200,
    )

    # Method 2 should be >= Method 1 at every point (cosine >= linear)
    for i in range(len(T_vals_m1)):
        assert M_vals_m2[i] >= M_vals_m1[i] - 1e-3, (
            f"At T={T_vals_m1[i]:.0f}: Method 2 ({M_vals_m2[i]:.0f}) < "
            f"Method 1 ({M_vals_m1[i]:.0f})"
        )


def test_check_names(strategy):
    """API STD 2RD has burst, collapse and combined (Method 1 M-T) checks."""
    assert strategy.check_names == ["burst", "collapse", "combined"]
    assert strategy.code_name == "API-STD-2RD"


# --- #8922: pressure capacities on t_min = t_nom - t_corr -------------------
# Case from issue #8922: OD 0.5 m, wall 20 mm, CA 4 mm, SMYS 450 MPa,
# SMTS 530 MPa, 24 MPa internal. Hand values on the 16 mm wall:
#   p_b = 0.45 * 980 MPa * ln(500/468) = 29.167653 MPa
#   SLS/ULS limit 0.80 * p_b = 23.334 MPa < 24 MPa, so burst fails.
# On the nominal 20 mm wall p_b would be 0.45 * 980 * ln(500/460) = 36.772 MPa
# and burst would pass at 0.816; that was the defect.

@pytest.fixture
def corroded_case():
    geometry = PipeGeometry(
        outer_diameter=0.5, wall_thickness=0.020, corrosion_allowance=0.004,
    )
    material = PipeMaterial(grade="X65", smys=450e6, smts=530e6)
    return geometry, material


def test_burst_uses_wall_after_corrosion_allowance(strategy, corroded_case):
    geometry, material = corroded_case
    util, details = strategy._check_burst(
        geometry, material, DesignLoads(internal_pressure=24e6),
    )
    assert details["t_min"] == pytest.approx(0.016, abs=1e-12)
    assert details["p_b"] / 1e6 == pytest.approx(29.167653, abs=5e-7)
    assert details["p_b_design"] / 1e6 == pytest.approx(23.334122, abs=5e-6)
    assert util == pytest.approx(24.0 / 23.334122, rel=1e-6)
    assert util > 1.0


def test_collapse_uses_wall_after_corrosion_allowance(strategy, corroded_case):
    geometry, material = corroded_case
    _, details = strategy._check_collapse(
        geometry, material, DesignLoads(external_pressure=10e6),
    )
    t, D, E, nu = 0.016, 0.5, material.youngs_modulus, material.poissons_ratio
    p_el = 2 * E * (t / D) ** 3 / (1 - nu**2)
    p_y = 2 * material.smys * t / D
    assert details["t_min"] == pytest.approx(t, abs=1e-12)
    assert details["p_el"] == pytest.approx(p_el, rel=1e-12)
    assert details["p_y"] == pytest.approx(p_y, rel=1e-12)
    assert details["p_c"] == pytest.approx(
        p_el * p_y / math.sqrt(p_el**2 + p_y**2), rel=1e-12,
    )


def test_combined_pressure_on_t_min_capacities_on_nominal(strategy, corroded_case):
    geometry, material = corroded_case
    _, burst = strategy._check_burst(
        geometry, material, DesignLoads(internal_pressure=24e6),
    )
    util, details = strategy._check_combined(
        geometry, material, DesignLoads(internal_pressure=24e6),
    )
    # 24 MPa exceeds 0.80 p_b on the corroded wall: outside the domain.
    assert details["p_b"] == pytest.approx(burst["p_b"], rel=1e-15)
    assert util == math.inf
    # T_y and M_y stay on the nominal wall.
    assert details["yield_tension"] == pytest.approx(
        strategy.compute_plastic_tension(geometry, material), rel=1e-15,
    )
    assert details["yield_moment"] == pytest.approx(
        (math.pi / 4) * 450e6 * (0.5 - 0.020) ** 2 * 0.020, rel=1e-12,
    )


def test_external_combined_uses_t_min_collapse(strategy, corroded_case):
    geometry, material = corroded_case
    loads = DesignLoads(external_pressure=5e6)
    _, collapse = strategy._check_collapse(geometry, material, loads)
    _, details = strategy._check_combined(geometry, material, loads)
    assert details["pressure_ratio"] == pytest.approx(-5e6 / collapse["p_c"], rel=1e-12)


def test_zero_corrosion_allowance_unchanged(strategy, material):
    geometry = PipeGeometry(outer_diameter=0.27305, wall_thickness=0.02144)
    _, details = strategy._check_burst(
        geometry, material, DesignLoads(internal_pressure=10e6),
    )
    D, t = 0.27305, 0.02144
    assert details["p_b"] == pytest.approx(
        0.45 * (448e6 + 531e6) * math.log(D / (D - 2 * t)), rel=1e-15,
    )
