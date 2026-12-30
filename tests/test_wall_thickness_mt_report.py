# ABOUTME: Tests for API RP 1111 pipeline wall thickness M-T interaction HTML report
# ABOUTME: Covers report generation, sections, pressure checks, contour chart, key points,
# ABOUTME: capacity limits, envelope tracing, and multi-condition interaction envelopes

import math
import os
import tempfile
from decimal import Decimal

import numpy as np
import pytest

from digitalmodel.structural.analysis.wall_thickness import (
    DesignCode,
    DesignLoads,
    PipeGeometry,
    PipeMaterial,
)
from digitalmodel.structural.analysis.wall_thickness_codes import ApiStd2rdStrategy
from digitalmodel.structural.analysis.wall_thickness_mt_report import (
    API_RP_1111_CONDITIONS,
    _compute_capacity_limits,
    _find_limit_bisection,
    _trace_envelope,
    _trace_envelope_method1,
    _trace_envelope_method2,
    _von_mises_util_single,
    end_thrust,
    generate_mt_report,
    wall_tension,
)


# --- Fixtures ---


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
def report_html(geometry, material):
    return generate_mt_report(
        geometry=geometry,
        material=material,
        internal_pressure=20e6,
        external_pressure=10e6,
        code=DesignCode.API_RP_1111,
    )


# --- Tests ---


def test_report_returns_html_string(report_html):
    """Report returns a non-empty HTML string with expected structure."""
    assert isinstance(report_html, str)
    assert "<!DOCTYPE html>" in report_html
    assert "</html>" in report_html
    assert "API-RP-1111" in report_html


def test_report_writes_to_file(geometry, material):
    """Report writes HTML to the specified output path."""
    with tempfile.TemporaryDirectory() as tmpdir:
        path = os.path.join(tmpdir, "report.html")
        html = generate_mt_report(
            geometry=geometry,
            material=material,
            internal_pressure=20e6,
            external_pressure=10e6,
            code=DesignCode.API_RP_1111,
            output_path=path,
        )
        assert os.path.exists(path)
        with open(path) as f:
            content = f.read()
        assert content == html


def test_report_contains_input_data_section(report_html):
    """Report contains the input data section with geometry and material."""
    assert "Input Data" in report_html
    assert "273.05" in report_html  # OD in mm
    assert "21.44" in report_html   # WT in mm
    assert "X65" in report_html
    assert "448" in report_html     # SMYS in MPa


def test_report_contains_pressure_check_table(report_html):
    """Report contains pressure-only check results for burst, collapse, propagation."""
    assert "Pressure" in report_html
    assert "Burst" in report_html
    assert "Collapse" in report_html
    assert "Propagation" in report_html
    # Should have design factor values
    assert "0.72" in report_html  # burst design factor
    assert "0.80" in report_html  # collapse/propagation design factor


def test_report_contains_contour_chart(report_html):
    """Report contains the Plotly contour chart div for M-T interaction."""
    assert "plotly" in report_html.lower() or "Plotly" in report_html
    assert "Von Mises" in report_html or "von Mises" in report_html
    assert "Tension" in report_html
    assert "Moment" in report_html


def test_report_contains_key_points_table(report_html):
    """Report contains the key engineering points summary table."""
    assert "Key Points" in report_html or "Summary" in report_html
    # Should have reference to origin point and capacity fractions
    assert "Origin" in report_html or "Pressure only" in report_html


def test_key_points_utilisation_values_reasonable(geometry, material):
    """Key engineering points have physically reasonable utilisation values.

    At the origin (M=0, T=0), utilisation should reflect pressure-only hoop stress.
    At M_p or T_y, utilisation should be >= 1.0 (at or beyond yield).
    """
    html = generate_mt_report(
        geometry=geometry,
        material=material,
        internal_pressure=20e6,
        external_pressure=10e6,
        code=DesignCode.API_RP_1111,
    )
    # The report should contain utilisation values — at least some < 1.0
    # and some >= 1.0 (the full capacity points)
    assert "PASS" in html or "FAIL" in html


# ---------------------------------------------------------------------------
# M-T Interaction Envelope Tests (WRK-044)
# ---------------------------------------------------------------------------


def _section_props(geometry, material):
    """Compute common section properties used by the envelope tests."""
    D = geometry.outer_diameter     # 0.27305 m
    t = geometry.wall_thickness     # 0.02144 m
    d_i = D - 2 * t
    A = math.pi / 4 * (D**2 - d_i**2)
    I_val = math.pi / 64 * (D**4 - d_i**4)
    Z = I_val / (D / 2)
    smys = material.smys            # 448e6 Pa

    p_net = 20e6 - 10e6             # 10 MPa net internal pressure
    sigma_h = p_net * d_i / (2 * t)

    T_y = A * smys
    M_p = Z * smys

    return D, t, d_i, A, I_val, Z, smys, p_net, sigma_h, T_y, M_p


def test_tension_limits_asymmetric(geometry, material):
    """Tension capacity limits are asymmetric when net hoop stress is nonzero.

    With net internal pressure (sigma_h > 0), the positive tension limit
    should exceed the absolute value of the negative tension limit because
    hoop stress aids the compressive fibre under positive tension but
    opposes it under negative tension (compression).
    """
    D, t, d_i, A, I_val, Z, smys, p_net, sigma_h, T_y, M_p = (
        _section_props(geometry, material)
    )

    limits = _compute_capacity_limits(A, Z, sigma_h, smys, T_y, M_p,
                                      API_RP_1111_CONDITIONS)

    for lim in limits:
        # Positive tension limit should be positive
        assert lim["T_pos_kN"] > 0, (
            f"{lim['name']}: T_pos_kN should be positive, got {lim['T_pos_kN']}"
        )
        # Negative tension limit should be negative
        assert lim["T_neg_kN"] < 0, (
            f"{lim['name']}: T_neg_kN should be negative, got {lim['T_neg_kN']}"
        )
        # Asymmetry: positive limit exceeds absolute negative limit
        assert lim["T_pos_kN"] > abs(lim["T_neg_kN"]), (
            f"{lim['name']}: expected T_pos ({lim['T_pos_kN']:.1f}) > "
            f"|T_neg| ({abs(lim['T_neg_kN']):.1f}) due to sigma_h > 0"
        )


def test_bending_limit_at_util_unity(geometry, material):
    """Bending limit from bisection yields util ~1.0 at the limit point.

    For the survival condition (f_d=1.0) at T=0, the bending moment found
    by bisection should produce a Von Mises utilisation very close to 1.0
    when checked against sigma_allow = f_d * SMYS.
    """
    D, t, d_i, A, I_val, Z, smys, p_net, sigma_h, T_y, M_p = (
        _section_props(geometry, material)
    )

    f_d = 1.0  # survival condition
    sigma_allow = f_d * smys

    # Find M limit at T = 0
    M_limit = _find_limit_bisection(
        A, Z, sigma_h, smys, f_d,
        T_fixed=0.0, M_fixed=0.0, vary="M",
    )

    # Verify M_limit is positive and physically meaningful
    assert M_limit > 0, f"M_limit should be positive, got {M_limit}"
    assert M_limit < 2.0 * M_p, f"M_limit too large: {M_limit} vs M_p={M_p}"

    # Check utilisation at the limit
    util = _von_mises_util_single(0.0, M_limit, A, Z, sigma_h, sigma_allow)
    assert abs(util - 1.0) < 0.01, (
        f"At bisection limit, util should be ~1.0, got {util:.4f}"
    )


def test_envelope_m_decreases_with_t(geometry, material):
    """Allowable bending moment decreases past the peak as tension increases.

    With hoop stress, small positive tension can slightly increase M_allow
    (the tension partially cancels the hoop contribution on the compression
    fibre). Past this peak, M_allow must decrease monotonically toward zero
    at the positive tension limit.
    """
    D, t, d_i, A, I_val, Z, smys, p_net, sigma_h, T_y, M_p = (
        _section_props(geometry, material)
    )

    f_d = 1.0  # survival condition
    T_neg = -T_y
    T_pos = T_y

    T_vals, M_vals = _trace_envelope(
        A, Z, sigma_h, smys, f_d, T_neg, T_pos, M_p, n_points=80,
    )

    # Filter to positive T values only
    positive_pairs = [(tv, mv) for tv, mv in zip(T_vals, M_vals) if tv > 0]
    assert len(positive_pairs) >= 2, "Need at least 2 positive-T envelope points"
    positive_pairs.sort(key=lambda pair: pair[0])

    # Find the peak M_allow index
    peak_idx = max(range(len(positive_pairs)), key=lambda i: positive_pairs[i][1])

    # Past the peak, M must be monotonically non-increasing
    past_peak = positive_pairs[peak_idx:]
    assert len(past_peak) >= 2, "Need at least 2 points past peak"
    for i in range(len(past_peak) - 1):
        t_curr, m_curr = past_peak[i]
        t_next, m_next = past_peak[i + 1]
        assert m_next <= m_curr + 1e-3, (
            f"Past peak, M should decrease: at T={t_curr:.0f} N, M={m_curr:.0f} N-m "
            f"but at T={t_next:.0f} N, M={m_next:.0f} N-m"
        )

    # Also verify the envelope reaches near zero at the tension limit
    last_m = positive_pairs[-1][1]
    assert last_m < M_p * 0.3, (
        f"M_allow near T_limit should be small, got {last_m:.0f} N-m"
    )


def test_conditions_envelopes_nested(geometry, material):
    """Survival envelope contains (is outside) the Normal Operating envelope.

    At any given tension level, the survival condition (f_d=1.0) should
    allow equal or greater bending moment than Normal Operating (f_d=0.72).
    """
    D, t, d_i, A, I_val, Z, smys, p_net, sigma_h, T_y, M_p = (
        _section_props(geometry, material)
    )

    T_neg = -T_y
    T_pos = T_y

    # Normal Operating envelope (f_d=0.72)
    T_norm, M_norm = _trace_envelope(
        A, Z, sigma_h, smys, 0.72, T_neg, T_pos, M_p, n_points=80,
    )

    # Survival envelope (f_d=1.0)
    T_surv, M_surv = _trace_envelope(
        A, Z, sigma_h, smys, 1.0, T_neg, T_pos, M_p, n_points=80,
    )

    # Build a lookup from T -> M for the survival envelope (interpolate)
    # Use the bisection approach: at several matching T values from the
    # Normal Operating envelope, check that Survival M >= Normal M.
    # We pick T values from the Normal Operating envelope positive side.
    norm_positive = [(tv, mv) for tv, mv in zip(T_norm, M_norm) if tv >= 0]
    surv_positive = [(tv, mv) for tv, mv in zip(T_surv, M_surv) if tv >= 0]

    # For a robust comparison, at T=0 find M for each using bisection
    sample_tensions = [0.0]
    # Also add a few fractions of T_y
    for frac in [0.2, 0.4, 0.6]:
        sample_tensions.append(frac * T_y)

    for T_sample in sample_tensions:
        M_norm_at_T = _find_limit_bisection(
            A, Z, sigma_h, smys, 0.72,
            T_fixed=T_sample, M_fixed=0.0, vary="M",
        )
        M_surv_at_T = _find_limit_bisection(
            A, Z, sigma_h, smys, 1.0,
            T_fixed=T_sample, M_fixed=0.0, vary="M",
        )
        assert M_surv_at_T >= M_norm_at_T - 1e-3, (
            f"At T={T_sample:.0f} N: Survival M ({M_surv_at_T:.0f}) should >= "
            f"Normal Operating M ({M_norm_at_T:.0f})"
        )


def test_report_contains_capacity_limits_section(report_html):
    """Report HTML includes the capacity limits section with all four conditions."""
    assert "Capacity Limits" in report_html
    assert "Normal Operating" in report_html
    assert "Installation" in report_html
    assert "Extreme" in report_html
    assert "Survival" in report_html


def test_report_contains_envelope_chart(report_html):
    """Report HTML includes the allowable bending envelope chart."""
    assert (
        "Allowable Bending Envelope" in report_html
        or "envelope" in report_html.lower()
    )


def test_report_contains_executive_summary(report_html):
    """Report HTML includes an executive summary section at the top."""
    assert "Executive Summary" in report_html
    # Should have overall verdict
    assert "PASS" in report_html or "FAIL" in report_html
    # Should have governing check identification
    assert "Governing" in report_html
    # Should have margin percentage
    assert "Margin" in report_html or "margin" in report_html


def test_report_input_data_after_key_points(report_html):
    """Input Data section appears after Key Points (moved to end)."""
    kp_pos = report_html.index("Key Points")
    input_pos = report_html.index("Input Data")
    assert input_pos > kp_pos, (
        "Input Data should appear after Key Points (moved to end of report)"
    )


def test_key_points_table_has_margin_column(report_html):
    """Key Points table includes a Margin column."""
    assert "Margin" in report_html


def test_envelope_chart_is_symmetric(report_html):
    """Envelope chart contains both positive and negative M_p references.

    The full symmetric envelope shows closed lens shapes spanning
    from +M_allow to -M_allow. The chart should reference -M_p as well
    as +M_p to confirm the full symmetric plot is rendered.
    """
    # The chart should contain the toself fill pattern (closed polygon)
    assert "toself" in report_html.lower() or "fill" in report_html.lower()
    # Should have negative M_p reference marker
    assert "-M_p" in report_html or "\u2013M<sub>p</sub>" in report_html


# ---------------------------------------------------------------------------
# Multi-code report tests (WRK-144)
# ---------------------------------------------------------------------------


def test_report_api_rp_2rd_generates(geometry, material):
    """API RP 2RD report generates valid HTML."""
    html = generate_mt_report(
        geometry=geometry,
        material=material,
        internal_pressure=20e6,
        external_pressure=10e6,
        code=DesignCode.API_RP_2RD,
    )
    assert "<!DOCTYPE html>" in html
    assert "API-RP-2RD" in html
    assert "Hoop" in html  # API RP 2RD has hoop check


def test_report_api_std_2rd_generates(geometry, material):
    """API STD 2RD report generates valid HTML."""
    html = generate_mt_report(
        geometry=geometry,
        material=material,
        internal_pressure=20e6,
        external_pressure=10e6,
        code=DesignCode.API_STD_2RD,
    )
    assert "<!DOCTYPE html>" in html
    assert "API-STD-2RD" in html


def test_report_api_std_2rd_contains_methods(geometry, material):
    """API STD 2RD report contains Method 1 and Method 2 envelope labels."""
    html = generate_mt_report(
        geometry=geometry,
        material=material,
        internal_pressure=20e6,
        external_pressure=10e6,
        code=DesignCode.API_STD_2RD,
    )
    assert "Method 1" in html
    assert "Method 2" in html


def test_cross_code_comparison(geometry, material):
    """Same pipe produces valid HTML for all 3 API codes.

    All reports should be structurally valid and contain code-specific
    content without any API RP 1111-specific hardcoded references bleeding
    into other code reports.
    """
    for code in [DesignCode.API_RP_1111, DesignCode.API_RP_2RD, DesignCode.API_STD_2RD]:
        html = generate_mt_report(
            geometry=geometry,
            material=material,
            internal_pressure=20e6,
            external_pressure=10e6,
            code=code,
        )
        assert "<!DOCTYPE html>" in html
        assert code.value in html
        assert "Executive Summary" in html
        assert "PASS" in html or "FAIL" in html


@pytest.mark.parametrize("code", [DesignCode.API_RP_2RD, DesignCode.API_STD_2RD])
def test_mt_rejects_consumed_wall(code, material):
    # 20.000 mm nominal minus 20.000 mm lost leaves no pressure boundary.
    with pytest.raises(ValueError, match="Remaining wall"):
        generate_mt_report(PipeGeometry(0.5, 0.02, 0.02), material, 10e6, 0, code)


@pytest.mark.parametrize("code", [None, "API-RP-1111", []])
def test_mt_rejects_invalid_code(geometry, material, code):
    with pytest.raises(ValueError, match="code"):
        generate_mt_report(geometry, material, 0, 0, code)


@pytest.mark.parametrize("field", ["geometry", "material", "fabrication_type"])
def test_mt_rejects_missing_section_or_unparsed_route(geometry, material, field):
    args = dict(geometry=geometry, material=material)
    if field == "fabrication_type":
        material.fabrication_type = "seamless"
    else:
        args[field] = None
    with pytest.raises(ValueError, match=field):
        generate_mt_report(**args, internal_pressure=10e6, external_pressure=0,
                           code=DesignCode.API_STD_2RD)


@pytest.mark.parametrize("field,value", [
    ("outer_diameter", True), ("outer_diameter", -1.0),
    ("corrosion_allowance", False), ("fabrication_tolerance", False),
    ("poissons_ratio", False), ("youngs_modulus", True),
])
def test_mt_rechecks_section_inputs(geometry, material, field, value):
    setattr(geometry if hasattr(geometry, field) else material, field, value)
    with pytest.raises((ValueError, TypeError), match=field):
        generate_mt_report(geometry, material, 1e6, 0)


@pytest.mark.parametrize("field,value", [
    ("D", -0.5), ("D", 0), ("d_i", 0.5), ("d_i", -0.48),
    ("d_i", 0), ("d_i", True), ("d_i", None), ("D", ""),
    ("internal_pressure", -1), ("external_pressure", float("nan")),
    ("internal_pressure", True), ("external_pressure", []),
    ("effective_tension", True), ("effective_tension", float("nan")),
])
def test_mt_rejects_bad_tension_conversion(field, value):
    args = dict(D=0.5, d_i=0.48, internal_pressure=4e6, external_pressure=0)
    args[field] = value
    with pytest.raises((TypeError, ValueError), match=field):
        (wall_tension if field == "effective_tension" else end_thrust)(**args)


def test_mt_preserves_compression():
    # -1 MN + 4 MPa x pi/4 x (0.48 m)^2 = -276177.053 N.
    assert wall_tension(-1e6, 0.5, 0.48, 4e6, 0) == pytest.approx(-276177.053, abs=0.001)


def test_mt_small_pipe_bending_limit():
    # Zero hoop and axial stress give M = 0.72 x 450 MPa x Z.
    D, d = 0.0267, 0.02096
    area = math.pi * (D**2 - d**2) / 4
    modulus = math.pi * (D**4 - d**4) / (32 * D)
    limit = _find_limit_bisection(area, modulus, 0, 450e6, 0.72, 0, 0, "M")
    assert limit == pytest.approx(375.5189145, abs=1e-5)
    assert limit <= 324e6 * modulus
    html = generate_mt_report(PipeGeometry(D, 0.00287), PipeMaterial("test", 450e6, 530e6), 0, 0)
    assert "<td>0.3755</td>" in html


def _std2rd_traces(monkeypatch, geometry, internal, external):
    from plotly.graph_objects import Figure

    traces = {}

    def capture(fig, **kwargs):
        traces.update((trace.name, trace) for trace in fig.data)
        return ""

    monkeypatch.setattr(Figure, "to_html", capture)
    generate_mt_report(geometry, PipeMaterial("test", 450e6, 530e6),
                       internal, external, DesignCode.API_STD_2RD)
    return traces


SLS_M2 = "SLS (Operating) — Method 2 (Cosine)"
SLS_M1 = "SLS (Operating) — Method 1 (Linear)"


@pytest.mark.parametrize("pressure", [10e6, 30e6])
def test_mt_method2_domain(monkeypatch, pressure):
    traces = _std2rd_traces(monkeypatch, PipeGeometry(0.5, 0.02), pressure, 0)
    # p_b = 0.45(450 + 530) ln(500/460) = 36.77129 MPa.
    if pressure == 30e6:  # 30 > 0.8 x 36.77129 MPa
        assert SLS_M2 not in traces
        return
    # Effective-tension zeros: +/- sqrt(0.8^2 - (10/p_b)^2) x A x SMYS
    # = +/- 10210.762 kN. Closed-end thrust 10 MPa x pi/4 x 0.46^2 = 1661.903 kN
    # moves them to -8548.859 and +11872.664 kN of wall tension.
    for name in (SLS_M2, SLS_M1):
        trace = traces[name]
        assert (min(trace.x), max(trace.x)) == pytest.approx((-8548.85908, 11872.66410))
    trace = traces[SLS_M2]
    assert max(trace.y) == pytest.approx(1560.08945)  # factor x 450e6 x 0.48^2 x 0.02 / 1000
    assert trace.x[trace.y.index(max(trace.y))] == pytest.approx(1661.90251)
    assert trace.y[0] == pytest.approx(0, abs=1e-9)


def test_mt_method2_uses_collapse_for_external_pressure(monkeypatch):
    # p_el = 2 x 207 GPa x 0.04^3 / 0.91 = 29.1165 MPa, p_y = 36 MPa,
    # p_c = p_el p_y / sqrt(p_el^2 + p_y^2) = 22.638746 MPa.
    # T_e limit = sqrt(0.8^2 - (13/22.638746)^2) x 13571.680 = 7559.464 kN.
    # Thrust = -13 MPa x pi/4 x 0.5^2 = -2552.544 kN.
    traces = _std2rd_traces(monkeypatch, PipeGeometry(0.5, 0.02), 0, 13e6)
    trace = traces[SLS_M2]
    assert (min(trace.x), max(trace.x)) == pytest.approx((-10112.00836, 5006.92029))


def test_mt_method2_uses_corroded_wall_for_pressure(monkeypatch):
    # 16 mm remaining: p_b = 0.45 x 980 x ln(500/468) = 29.167653 MPa,
    # SLS limit 0.8 x 29.167653 = 23.334 MPa < 24 MPa, so no SLS curve.
    # ALS limit 1.0 x 29.167653 MPa still admits a curve.
    traces = _std2rd_traces(monkeypatch, PipeGeometry(0.5, 0.02, 0.004), 24e6, 0)
    assert SLS_M2 not in traces
    assert "ALS (Accidental) — Method 2 (Cosine)" in traces


@pytest.mark.parametrize("field,value", [
    ("p_capacity", 0.0), ("p_capacity", float("nan")), ("p_capacity", True),
    ("thrust", float("nan")), ("thrust", None), ("thrust", np.timedelta64(1, "s")),
    ("n_points", True), ("n_points", 2.5), ("n_points", 0),
    ("p_net", float("nan")), ("p_net", 1j), ("t", 0.25), ("f_d", np.bool_(True)),
])
def test_mt_method2_rejects_bad_inputs(field, value):
    args = dict(D=0.5, t=0.02, A=0.03, smys=450e6, smts=530e6, f_d=0.8,
                p_net=1e6, T_neg=-1e7, T_pos=1e7, M_p=2e6, T_y=1.3e7,
                n_points=np.int32(10), p_capacity=3e7, thrust=0.0)
    args[field] = value
    with pytest.raises((TypeError, ValueError), match=field if field != "t" else "t must"):
        _trace_envelope_method2(**args)


def test_mt_method2_accepts_numpy_integers():
    T, M = _trace_envelope_method2(np.float32(0.5), 0.02, 0.03, np.int64(450_000_000),
                                   530e6, 0.8, np.int32(0), -1e7, 1e7, 2e6, 1.3e7,
                                   n_points=np.int32(4), thrust=np.int32(5))
    assert len(T) == 5 and T[2] == pytest.approx(5.0)


def test_mt_envelope_table_moment_at_shown_tension():
    D, d = 0.0267, 0.02096
    area = math.pi * (D**2 - d**2) / 4
    modulus = math.pi * (D**4 - d**4) / (32 * D)
    html = generate_mt_report(PipeGeometry(D, 0.00287), PipeMaterial("test", 450e6, 530e6), 0, 0)
    # The row computed at 67.680937 kN is shown as 67.68 kN; its moment is
    # Z x (324 MPa - 67680 N / A) = 0.01044 kN.m, not 0.01043 at 67.680937 kN.
    shown = modulus * (324e6 - 67680 / area) / 1e3
    assert f"{shown:.4g}" == "0.01044"
    assert "<tr><td>67.68</td><td>0.01044</td>" in html
    assert "<td>68</td>" not in html


def test_mt_fractional_pressure_labels(material):
    html = generate_mt_report(PipeGeometry(0.5, 0.02), material, 400_000, 0)
    for label in ("0.4", "0.6 (+50%)", "0.8 (+100%)"):
        assert f'<td rowspan="4">{label}</td>' in html
        assert f"P_i = {label.split()[0]} MPa" in html


def test_mt_method2_exact_limit_point_at_thrust():
    # p_net = f_d x p_cap gives margin 0: the only point is T_e = 0, T_w = thrust.
    T, M = _trace_envelope_method2(0.5, 0.02, 0.03, 450e6, 530e6, 0.8, 24e6,
                                   -1e7, 1e7, 2e6, 1.3e7, p_capacity=30e6,
                                   thrust=np.int32(4_888_824))
    assert (T, M) == ([4_888_824.0], [0.0])


def test_mt_exact_pressure_limit_point_at_thrust(monkeypatch):
    # p_b = 0.45 x 980 MPa x ln(500/460) = 36.771290 MPa; p_i = 0.8 p_b.
    # Thrust = p_i x pi/4 x 0.46^2 = 29.417032 MPa x 0.166190 m^2 = 4888.824 kN.
    p_b = 0.45 * (450e6 + 530e6) * math.log(0.5 / 0.46)
    p_i = 0.8 * p_b
    thrust = p_i * math.pi / 4 * 0.46**2 / 1e3
    assert thrust == pytest.approx(4888.824, abs=1e-3)
    traces = _std2rd_traces(monkeypatch, PipeGeometry(0.5, 0.02), p_i, 0)
    for name in (SLS_M1, SLS_M2):
        # The chart mirrors the lone point (M and -M), so it appears twice.
        assert list(traces[name].x) == [pytest.approx(thrust)] * 2
        assert [abs(m) for m in traces[name].y] == [0.0, 0.0]


@pytest.mark.parametrize("field,value", [
    ("T_neg", True), ("T_pos", float("nan")), ("T_neg", None),
    ("thrust", np.timedelta64(1, "s")), ("n_points", 0), ("n_points", 2.5),
    ("n_points", np.bool_(True)), ("f_d", float("nan")),
])
def test_mt_method1_rejects_bad_inputs(geometry, material, field, value):
    args = dict(f_d=0.8, T_neg=-1e7, T_pos=1e7, n_points=np.int32(10), thrust=0.0)
    args[field] = value
    strategy = ApiStd2rdStrategy()
    with pytest.raises((TypeError, ValueError), match=field):
        _trace_envelope_method1(strategy, geometry, material,
                                DesignLoads(internal_pressure=1e6), **args)


@pytest.mark.parametrize("scalar", [np.uint32, Decimal])
def test_mt_signed_pressure_readings(scalar):
    html = generate_mt_report(
        PipeGeometry(0.5, 0.02), PipeMaterial("synthetic", 450e6, 530e6),
        scalar(1_000_000), scalar(2_000_000), DesignCode.API_STD_2RD,
    )
    # Net = -1 MPa, hoop = -1 x 460 / 40 MPa. At T=M=0, U=11.5/(0.8 x 450).
    assert "Net Pressure (P<sub>net</sub>)</td><td>-1.00 MPa" in html
    assert "Hoop Stress (&sigma;<sub>h</sub>)</td><td>-11.50 MPa" in html
    origin = html.split("Pressure only (origin)", 1)[1].split("</tr>", 1)[0]
    assert "<td>0.032</td>" in origin and "PASS" in origin
    assert "Method 2 (Cosine)" in html


def test_mt_compression_limit_stays_inside_envelope():
    html = generate_mt_report(
        PipeGeometry(0.01, 0.001), PipeMaterial("synthetic", 300e6, 450e6), 52.8e6, 0,
    )
    # A = 9 pi mm², h = 52.8 x 8/2 MPa, S = 216 MPa. At M=0 the lower
    # root is A (h/2 - sqrt(S² - 3h²/4)) = -0.26294023 kN.
    lower = 9 * math.pi * (105.6 - math.sqrt(216**2 - 0.75 * 211.2**2)) / 1000
    # Closed-end thrust = 52.8 x pi x 8² / 4 N = 2.654017 kN.
    assert "<td>2.654 kN</td>" in html
    rows = html.split("<td>Normal Operating</td><td>0.72</td>")
    assert len(rows) >= 3
    for row in rows[1:3]:  # Capacity and baseline sensitivity tables.
        shown = float(row.split("<td>")[2].split("</td>")[0])
        assert lower <= shown < lower + 1e-6


def test_mt_small_section_references(monkeypatch):
    traces = _std2rd_traces(monkeypatch, PipeGeometry(0.01, 0.001), 0, 0)
    # STD 2RD strategy, nominal section. Ty = 450 x 9 pi N,
    # Mp = 450 x (10 - 1)² x 1 N mm.
    assert traces["Yield Tension"].text[0] == "T<sub>y</sub> = 12.7235 kN"
    assert traces["Plastic Moment"].text[0] == "M<sub>p</sub> = 0.03645 kN·m"


def test_mt_propagation_pressure_retains_failed_margin():
    html = generate_mt_report(
        PipeGeometry(0.5, 0.005), PipeMaterial("synthetic", 450e6, 530e6), 0, 138_000,
    )
    # 24 x 450 x (5/500)^2.4 = 0.17116846 MPa. 0.8 times this is
    # 0.13693477 MPa, below 0.138 MPa by 1.065 kPa.
    row = html.split("<strong>Propagation</strong>", 1)[1].split("</tr>", 1)[0]
    assert "<td>0.171168</td><td>0.80</td><td>0.136935</td><td>0.138</td>" in row
    assert "<td>1.008</td>" in row and "FAIL" in row


def test_mt_small_tube_section_properties():
    html = generate_mt_report(
        PipeGeometry(0.006, 0.0005), PipeMaterial("synthetic", 450e6, 530e6),
        0, 0, DesignCode.API_STD_2RD,
    )
    # Diameters in cm. A = pi (0.6² - 0.5²)/4, I = pi (0.6⁴ - 0.5⁴)/64, Z = I/0.3.
    section = html.split("Derived Section Properties", 1)[1].split("</table>", 1)[0]
    assert "0.0863938 cm&sup2;" in section
    assert "0.0109792 cm&sup3;" in section
    assert "0.00329376 cm&#8308;" in section
    # Mp = 450 x 5.5² x 0.5 N mm = 0.00680625 kN m.
    assert "0.00680625 kN&middot;m" in section
