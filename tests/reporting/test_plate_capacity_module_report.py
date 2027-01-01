# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks and delivery integrity of the plate_capacity module report (#7844).

Expected values are the hand calculations H1 to H7 of the report, section 5,
an independent Navier double series for the simply supported square and an
independent Galerkin solution for the clamped square, never builder output.
"""
import copy
from datetime import datetime, timedelta
from fractions import Fraction
import importlib.util
import json
import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.common.validate import finite

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_plate_capacity_module_report.py"
REPORT = ROOT / "docs/reports/modules/plate_capacity"
EXACT = {"rel": 1e-12, "abs": 0}
E, NU, FY = 210000.0, 0.3, 355.0


def builder():
    spec = importlib.util.spec_from_file_location("plate_capacity_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def square(t, b):
    return 4 * math.pi**2 * E / (12 * (1 - NU**2)) * (t / b) ** 2


def navier_square(terms=801, nu=NU):
    """Centre deflection and moment coefficients of a simply supported square."""
    w = m = 0.0
    for i in range(1, terms, 2):
        for j in range(1, terms, 2):
            sign = (-1) ** ((i + j) // 2 - 1)
            w += sign / (i * j * (i * i + j * j) ** 2)
            m += sign * (i * i + nu * j * j) / (i * j * (i * i + j * j) ** 2)
    return 16 * w / math.pi**6, 16 * m / math.pi**4


def galerkin_clamped(terms, nu=Fraction(3, 10)):
    """Centre w, centre M and edge-midpoint M coefficients of a clamped square.

    Ritz-Galerkin on [-1, 1]^2 with the clamped, doubly symmetric basis
    (1 - x^2)^2 x^2i (1 - y^2)^2 y^2j, D = q = 1, exact rational arithmetic.
    For a clamped boundary the Gaussian-curvature term integrates to zero, so the
    stiffness is the integral of the products of the Laplacians.
    """
    def integral(a, b):
        return sum(Fraction(2 * ca * cb, pa + pb + 1)
                   for pa, ca in a.items() for pb, cb in b.items() if (pa + pb) % 2 == 0)

    def value(poly, t):
        return sum(c * Fraction(t) ** p for p, c in poly.items())

    basis = [{2 * i: 1, 2 * i + 2: -2, 2 * i + 4: 1} for i in range(terms)]
    second = [{p - 2: c * p * (p - 1) for p, c in g.items() if p >= 2} for g in basis]
    p0 = [[integral(a, b) for b in basis] for a in basis]
    p2 = [[integral(a, b) for b in basis] for a in second]
    p22 = [[integral(a, b) for b in second] for a in second]
    load = [integral(g, {0: 1}) for g in basis]

    def k(i, j, m, n):
        return p22[i][m] * p0[j][n] + p2[i][m] * p2[n][j] + p2[m][i] * p2[j][n] + p0[i][m] * p22[j][n]

    pairs = [(i, j) for i in range(terms) for j in range(i, terms)]

    def columns(m, n):
        return [(m, n)] if m == n else [(m, n), (n, m)]

    rows = []
    for i, j in pairs:
        row = [sum(k(i, j, a, b) for a, b in columns(m, n)) for m, n in pairs]
        rows.append(row + [load[i] * load[j]])
    size = len(pairs)
    for c in range(size):
        pivot = rows[c][c]
        for r in range(c + 1, size):
            factor = rows[r][c] / pivot
            if factor:
                rows[r] = [x - factor * y for x, y in zip(rows[r], rows[c])]
    coef = [Fraction(0)] * size
    for r in range(size - 1, -1, -1):
        coef[r] = (rows[r][size] - sum(rows[r][q] * coef[q] for q in range(r + 1, size))) / rows[r][r]
    v0 = [value(g, 0) for g in basis]
    v2 = [value(g, 0) for g in second]
    edge = [value(g, 1) for g in second]

    def evaluate(fx, fy):
        return sum(c * sum(fx[a] * fy[b] for a, b in columns(m, n)) for c, (m, n) in zip(coef, pairs))

    w, wxx, wyy = evaluate(v0, v0), evaluate(v2, v0), evaluate(v0, v2)
    return float(w / 16), float(-(wxx + nu * wyy) / 4), float(-evaluate(edge, v0) / 4)



def assert_bending_values(data):
    """Check both support records and the series results for the report square.

    Numeric fields require finite real scalars, including NumPy scalars.
    The series bounds must match the hand calculations. The two simply
    supported edge fields must be null and all three refusal flags true.
    """
    # H4 and H5: square a = 800 mm, t = 12 mm, q = 0.02 MPa, E = 210 000 MPa.
    a, t, q = 800.0, 12.0, 0.02
    rigidity = E * t**3 / (12 * (1 - NU**2))
    ss, cl = data["bending_simply_supported"], data["bending_clamped"]
    for result, alpha, beta in ((ss, 0.00406, 0.0479), (cl, 0.00126, 0.0231)):
        w = alpha * q * a**4 / rigidity
        moment = beta * q * a**2
        stress = 6 * beta * q * a**2 / t**2
        expected = {
            "rigidity_n_mm": rigidity,
            "w_mm": w,
            "w_over_t": w / t,
            "mx_n_mm_per_mm": moment,
            "my_n_mm_per_mm": moment,
            "sigma_x_mpa": stress,
            "sigma_y_mpa": stress,
            "a_over_t": a / t,
        }
        for field, value in expected.items():
            assert finite(field, result[field]) == pytest.approx(value, **EXACT), field
        assert result["my_n_mm_per_mm"] == result["mx_n_mm_per_mm"]
    assert rigidity == pytest.approx(33_230_769.231, abs=5e-4)
    assert ss["w_mm"] == pytest.approx(1.000865, abs=5e-7)
    assert ss["sigma_x_mpa"] == pytest.approx(25.546667, abs=5e-7)
    assert ss["edge_mx_n_mm_per_mm"] is None and ss["edge_sigma_x_mpa"] is None
    assert cl["w_mm"] == pytest.approx(0.310613, abs=5e-7)
    assert cl["sigma_x_mpa"] == pytest.approx(12.32, **EXACT)
    edge_moment = finite("edge_mx_n_mm_per_mm", cl["edge_mx_n_mm_per_mm"])
    assert edge_moment == pytest.approx(-0.0513 * q * a**2, **EXACT)
    assert finite("edge_sigma_x_mpa", cl["edge_sigma_x_mpa"]) == pytest.approx(-27.36, **EXACT)
    # N: the rounded simply supported coefficients lie within half a unit of
    # their last digit of the Navier series.
    assert finite("navier_terms", data["navier_terms"]) == 801
    alpha, beta = navier_square()
    assert finite("navier_alpha", data["navier_alpha"]) == pytest.approx(alpha, rel=1e-9)
    assert finite("navier_beta", data["navier_beta"]) == pytest.approx(beta, rel=1e-9)
    assert abs(alpha - 0.00406) < 5e-6 and abs(beta - 0.0479) < 5e-5
    # Refusals: non-square, nu other than 0.3, the wrong support helper.
    assert data["refusals"] == {"non_square": True, "nu_0_25": True, "support_mismatch": True}
    # G: the clamped coefficients against a converged Galerkin solution.
    assert finite("galerkin_terms", data["galerkin_terms"]) == 12
    alpha, beta, edge = galerkin_clamped(12)
    coarse = galerkin_clamped(10)
    assert abs(alpha - coarse[0]) < 1e-11 and abs(beta - coarse[1]) < 1e-8
    assert abs(edge - coarse[2]) < 2e-6
    assert finite("galerkin_alpha", data["galerkin_alpha"]) == pytest.approx(alpha, rel=1e-12)
    assert finite("galerkin_beta", data["galerkin_beta"]) == pytest.approx(beta, rel=1e-12)
    assert finite("galerkin_edge", data["galerkin_edge"]) == pytest.approx(edge, rel=1e-12)
    assert alpha == pytest.approx(0.0012653, abs=5e-8)
    assert beta == pytest.approx(0.022905, abs=5e-7)
    assert edge == pytest.approx(-0.051334, abs=2e-6)
    # Edge coefficient within half a unit of its last digit; F3: the centre
    # coefficients are not (0.00126 is 0.42 % low, 0.0231 is 0.85 % high).
    assert abs(edge - -0.0513) < 5e-5
    assert abs(alpha - 0.00126) > 5e-6 and abs(beta - 0.0231) > 5e-5


def assert_curve_values(data):
    # H6. MIT 2.080J (Fall 2013), Lecture 11 §11.2, Eqs. 11.15–11.16,
    # Lecture 4 Eq. 4.60: k=4 and D=Et³/[12(1-ν²)] for the comparator.
    # The legacy curves have no established published benchmark.
    curve = data["curve_212"]
    assert curve["capacity_status"] == "NOT_EVALUATED"
    assert curve["x1"] == 50
    assert curve["n"] == pytest.approx(400 / 53, **EXACT)
    assert curve["sig_cr10"] == pytest.approx(64422.641509434, **EXACT)
    assert data["linear_excess_over_yield_psi"] == pytest.approx(28422.641509434, **EXACT)
    assert curve["sig_cr11"] == pytest.approx(7864.1424, **EXACT)
    rigidity = 30e6 * 0.25**3 / 10.92
    stress = 4 * math.pi**2 * rigidity / (25**2 * 0.25)
    assert data["elastic_square_psi"] == pytest.approx(stress, **EXACT)
    assert data["curve_11_difference_pct"] == pytest.approx(100 * (7864.1424 / stress - 1), **EXACT)
    # H7. A separate abscissa of 40 gives 19,660,356 / 1600 psi.
    assert curve["sig_cr12"] == pytest.approx(12287.7225, **EXACT)
    assert (curve["a_1"], curve["a_2"], curve["a_3"]) == (5, 1.25, 1.125)
    assert curve["p_1"] == pytest.approx(61438.6125, **EXACT)
    assert curve["P_2"] == 39000
    assert curve["p_3"] == 30000


def assert_hand_values(data):
    # H1: k = 4 for the simply supported square.
    assert data["square_sigma_cr_MPa"] == pytest.approx(square(12.0, 800.0), **EXACT)
    assert data["square_sigma_cr_MPa"] == pytest.approx(170.820, abs=5e-4)
    # H2: r = 2.5 lies between sqrt(6) and sqrt(12), so m = 3.
    assert data["aspect_ratio"] == 2.5
    assert data["governing_half_waves"] == 3
    assert data["k_m2"] == pytest.approx((0.8 + 1.25) ** 2, **EXACT)
    assert data["k_m3"] == pytest.approx((1.2 + 2.5 / 3) ** 2, **EXACT)
    assert data["k_min"] == data["k_m3"]
    assert data["rect_sigma_cr_MPa"] == pytest.approx(square(12.0, 800.0) * (1.2 + 2.5 / 3) ** 2 / 4, **EXACT)
    assert data["transition_tie_half_waves"] == 2
    # H3: Perry-Robertson smaller root at L/r = 80, eta = 0.2.
    lam = 80 / math.pi * math.sqrt(FY / E)
    s = 1 + 0.2 + lam**2
    q = (s - math.sqrt(s * s - 4 * lam**2)) / (2 * lam**2)
    assert data["strut_reduced_slenderness"] == pytest.approx(lam, **EXACT)
    assert data["strut_strength_ratio"] == pytest.approx(q, rel=1e-12)
    assert data["strut_stress_MPa"] == pytest.approx(FY * q, rel=1e-12)
    sigma = FY * q
    assert sigma * (1 + 0.2 / (1 - sigma / (FY / lam**2))) == pytest.approx(FY, rel=1e-12)
    # F1 (fixed in revision B): a boolean aspect ratio is refused.
    assert data["f1_boolean_aspect_refused"] is True
    assert_bending_values(data)
    assert_curve_values(data)


def test_public_functions_match_hand_values(tmp_path):
    assert_hand_values(builder().calculate(tmp_path / "calc"))


def test_delivered_results_match_hand_values():
    assert_hand_values(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


@pytest.mark.parametrize("group, field, wrong_value", [
    (None, "strut_stress_MPa", 230.0),
    ("bending_simply_supported", "w_over_t", 0.0),
    ("bending_clamped", "w_over_t", 0.0),
    ("bending_simply_supported", "sigma_y_mpa", 0.0),
    ("bending_clamped", "sigma_y_mpa", 0.0),
])
def test_regenerated_wrong_value_fails_hand_checks(tmp_path, monkeypatch, group, field, wrong_value):
    module = builder()
    original = module.calculate

    def wrong(scratch):
        data = copy.deepcopy(original(scratch))
        target = data[group] if group else data
        target[field] = wrong_value
        return data

    monkeypatch.setattr(module, "calculate", wrong)
    module.build(tmp_path / "scratch", tmp_path / "out")
    with pytest.raises(AssertionError, match=field if group else None):
        assert_hand_values(json.loads((tmp_path / "out/results.json").read_text(encoding="utf-8")))


@pytest.mark.parametrize("field", ["w_over_t", "sigma_y_mpa"])
def test_bending_rejects_missing_column(field):
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    for group in ("bending_simply_supported", "bending_clamped"):
        del data[group][field]
    with pytest.raises(KeyError, match=field):
        assert_bending_values(data)


@pytest.mark.parametrize("field", ["w_over_t", "sigma_y_mpa"])
def test_bending_rejects_invalid_scalars(field):
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    result = data["bending_clamped"]
    for value in (
        None, True, np.bool_(False), np.ma.masked, np.ma.array(result[field], mask=True),
        math.nan, math.inf, timedelta(days=1), datetime(2000, 1, 1),
        np.timedelta64(1, "D"), np.datetime64("2000-01-01"), complex(result[field]), "bad",
    ):
        result[field] = value
        with pytest.raises((TypeError, ValueError), match=field):
            assert_bending_values(data)
    # Integer zeros are valid numbers but disagree with the hand calculation.
    for value in (np.int64(0), np.uint32(0)):
        result[field] = value
        with pytest.raises(AssertionError, match=field):
            assert_bending_values(data)


def test_bending_series_bounds_accept_numpy_integers_but_refuse_durations():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    data["navier_terms"] = np.uint32(801)
    data["galerkin_terms"] = np.int64(12)
    assert_bending_values(data)
    for field in ("navier_terms", "galerkin_terms"):
        duration = np.timedelta64(int(data[field]), "D")
        with pytest.raises(TypeError, match=field):
            assert_bending_values({**data, field: duration})


def test_scratch_inside_checkout_is_refused():
    with pytest.raises(ValueError, match="outside the checkout"):
        builder().calculate(ROOT / "scratch-in-checkout")


def test_delivery_rebuilds_byte_identical_with_valid_links(tmp_path):
    module = builder()
    module.kit.check_delivery(module.SPEC, module.build, tmp_path)


def test_reviewed_revision_holds_bound_sources():
    module = builder()
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    try:
        module.kit.check_reviewed_revision(module.SPEC, manifest)
    except LookupError as exc:
        pytest.skip(str(exc))


def test_curve_cannot_be_rendered_as_a_pass():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    data["curve_212"]["capacity_status"] = "PASS"
    with pytest.raises(ValueError, match="design capacity"):
        builder().sections(data)


@pytest.mark.parametrize("step", [
    "m, n &lt; 801", "i, j &lt; 12", "q a⁴ = 0.02 × 800⁴ = 8.192 × 10⁹ N·mm²",
])
def test_rendered_bending_method_and_units(step):
    assert step in (REPORT / "index.html").read_text(encoding="utf-8")


def test_rendered_hand_steps_match_independent_values():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    section = page.split('<h2 id="s5">', 1)[1].split('<h2 id="s6">', 1)[0]
    base = math.pi**2 * E / (12 * (1 - NU**2))
    lam = 80 / math.pi * math.sqrt(FY / E)
    rigidity = E * 12**3 / (12 * (1 - NU**2))
    for text in (
        f"π² × 210 000/(12 × 0.91) = {base:,.3f}".replace(",", " ") + " MPa",
        f"= {square(12.0, 800.0):.3f} MPa",
        f"k(3) = (1.2 + 0.833333)² = {(1.2 + 2.5 / 3) ** 2:.6f}",
        f"= {square(12.0, 800.0) * (1.2 + 2.5 / 3) ** 2 / 4:.3f} MPa",
        f"w/t = {0.00406 * 0.02 * 800**4 / rigidity / 12:.6f},",
        "sig_cr10 = 64 800 − 50 × (400/53) = 64422.642 psi, above yield",
        "sig_cr11 = 19 660 356/2500 = 7864.1424 psi",
        "p_1 = 5 × 12287.7225 = 61438.6125 lbf",
        "P_2 = p_3 + 1.125 × 8000 = 39000 lbf",
        f"λ̄ = 80/π × √(355/210 000) = {lam:.6f}",
    ):
        assert text in section, text
    tie = (2 / math.sqrt(6) + math.sqrt(6) / 2) ** 2
    assert f"k = {tie:.6f}" in section


def test_review_282_table_deflection_coefficients():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    # N and G from the independent series solutions checked above.
    for label, alpha in (("Navier series α", 0.004062352661), ("Galerkin α", 0.001265319088)):
        cell = page.split(f"<td>{label}", 1)[1].split("</td><td>", 1)[1].split("</td>", 1)[0]
        assert float(cell) == pytest.approx(alpha, rel=1e-6)


def _bool_accepting(original):
    """A revision A style coefficient: booleans pass as 1 and 0."""
    def coefficient(aspect_ratio, *args, **kwargs):
        if isinstance(aspect_ratio, (bool, np.bool_)):
            return (float(aspect_ratio) + 1 / float(aspect_ratio or 1)) ** 2
        return original(aspect_ratio, *args, **kwargs)
    return coefficient


def test_failed_f1_probe_writes_no_report(tmp_path, monkeypatch):
    # Review of #7912, point 1: an older package must not yield a report saying F1 is fixed.
    from digitalmodel.structural.plate_capacity import classical_elastic_buckling as ceb

    monkeypatch.setattr(ceb, "plate_buckling_coefficient", _bool_accepting(ceb.plate_buckling_coefficient))
    module = builder()
    assert module.calculate(tmp_path / "calc")["f1_boolean_aspect_refused"] is False
    out = tmp_path / "out"
    with pytest.raises(ValueError, match="f1_boolean_aspect_refused must be True"):
        module.build(tmp_path / "scratch", out)
    assert not out.exists()


@pytest.mark.parametrize("value", [
    False, None, math.nan, 1, 1.0, np.bool_(True), np.int64(1), "True", "", [True],
    np.ma.masked, np.timedelta64(1, "D"), complex(1, 0), "missing",
])
def test_f1_result_other_than_true_writes_no_report(tmp_path, monkeypatch, value):
    module = builder()
    original = module.calculate

    def failed(scratch):
        data = copy.deepcopy(original(scratch))
        if isinstance(value, str) and value == "missing":
            del data["f1_boolean_aspect_refused"]
        else:
            data["f1_boolean_aspect_refused"] = value
        return data

    monkeypatch.setattr(module, "calculate", failed)
    out = tmp_path / "out"
    with pytest.raises(ValueError, match="f1_boolean_aspect_refused must be True"):
        module.build(tmp_path / "scratch", out)
    assert not out.exists()
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    data["f1_boolean_aspect_refused"] = None
    with pytest.raises(ValueError, match="f1_boolean_aspect_refused must be True"):
        module.sections(data)
