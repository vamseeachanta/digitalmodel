# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks and delivery integrity of the plate_capacity module report (#7844).

Expected values are the hand calculations H1 to H5 of the report, section 5,
an independent Navier double series for the simply supported square and an
independent Galerkin solution for the clamped square, never builder output.
"""
import copy
from fractions import Fraction
import importlib.util
import json
import math
from pathlib import Path

import pytest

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
    # H4 and H5: square a = 800 mm, t = 12 mm, q = 0.02 MPa, E = 210 000 MPa.
    a, t, q = 800.0, 12.0, 0.02
    rigidity = E * t**3 / (12 * (1 - NU**2))
    ss, cl = data["bending_simply_supported"], data["bending_clamped"]
    for result, alpha, beta in ((ss, 0.00406, 0.0479), (cl, 0.00126, 0.0231)):
        assert result["rigidity_n_mm"] == pytest.approx(rigidity, **EXACT)
        assert result["w_mm"] == pytest.approx(alpha * q * a**4 / rigidity, **EXACT)
        assert result["mx_n_mm_per_mm"] == pytest.approx(beta * q * a**2, **EXACT)
        assert result["my_n_mm_per_mm"] == result["mx_n_mm_per_mm"]
        assert result["sigma_x_mpa"] == pytest.approx(6 * beta * q * a**2 / t**2, **EXACT)
        assert result["a_over_t"] == pytest.approx(a / t, **EXACT)
    assert rigidity == pytest.approx(33_230_769.231, abs=5e-4)
    assert ss["w_mm"] == pytest.approx(1.000865, abs=5e-7)
    assert ss["sigma_x_mpa"] == pytest.approx(25.546667, abs=5e-7)
    assert ss["edge_mx_n_mm_per_mm"] is None and ss["edge_sigma_x_mpa"] is None
    assert cl["w_mm"] == pytest.approx(0.310613, abs=5e-7)
    assert cl["sigma_x_mpa"] == pytest.approx(12.32, **EXACT)
    assert cl["edge_mx_n_mm_per_mm"] == pytest.approx(-0.0513 * q * a**2, **EXACT)
    assert cl["edge_sigma_x_mpa"] == pytest.approx(-27.36, **EXACT)
    # N: the rounded simply supported coefficients lie within half a unit of
    # their last digit of the Navier series.
    alpha, beta = navier_square()
    assert data["navier_alpha"] == pytest.approx(alpha, rel=1e-9)
    assert data["navier_beta"] == pytest.approx(beta, rel=1e-9)
    assert abs(alpha - 0.00406) < 5e-6 and abs(beta - 0.0479) < 5e-5
    # Refusals: non-square, nu other than 0.3, the wrong support helper.
    assert data["refusals"] == {"non_square": True, "nu_0_25": True, "support_mismatch": True}
    # G: the clamped coefficients against a converged Galerkin solution.
    alpha, beta, edge = galerkin_clamped(12)
    coarse = galerkin_clamped(10)
    assert abs(alpha - coarse[0]) < 1e-11 and abs(beta - coarse[1]) < 1e-8
    assert abs(edge - coarse[2]) < 2e-6
    assert data["galerkin_terms"] == 12
    assert data["galerkin_alpha"] == pytest.approx(alpha, rel=1e-12)
    assert data["galerkin_beta"] == pytest.approx(beta, rel=1e-12)
    assert data["galerkin_edge"] == pytest.approx(edge, rel=1e-12)
    assert alpha == pytest.approx(0.0012653, abs=5e-8)
    assert beta == pytest.approx(0.022905, abs=5e-7)
    assert edge == pytest.approx(-0.051334, abs=2e-6)
    # Edge coefficient within half a unit of its last digit; F3: the centre
    # coefficients are not (0.00126 is 0.42 % low, 0.0231 is 0.85 % high).
    assert abs(edge - -0.0513) < 5e-5
    assert abs(alpha - 0.00126) > 5e-6 and abs(beta - 0.0231) > 5e-5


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


def test_public_functions_match_hand_values(tmp_path):
    assert_hand_values(builder().calculate(tmp_path / "calc"))


def test_delivered_results_match_hand_values():
    assert_hand_values(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_regenerated_wrong_value_fails_hand_checks(tmp_path, monkeypatch):
    module = builder()
    original = module.calculate

    def wrong(scratch):
        data = copy.deepcopy(original(scratch))
        data["strut_stress_MPa"] = 230.0
        return data

    monkeypatch.setattr(module, "calculate", wrong)
    module.build(tmp_path / "scratch", tmp_path / "out")
    with pytest.raises(AssertionError):
        assert_hand_values(json.loads((tmp_path / "out/results.json").read_text(encoding="utf-8")))


def test_scratch_inside_checkout_is_refused():
    with pytest.raises(ValueError, match="outside the checkout"):
        builder().calculate(ROOT / "scratch-in-checkout")


def test_delivery_rebuilds_byte_identical_with_valid_links(tmp_path):
    module = builder()
    module.kit.check_delivery(module.SPEC, module.build, tmp_path)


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
    for text in (
        f"π² × 210 000/(12 × 0.91) = {base:,.3f}".replace(",", " ") + " MPa",
        f"= {square(12.0, 800.0):.3f} MPa",
        f"k(3) = (1.2 + 0.833333)² = {(1.2 + 2.5 / 3) ** 2:.6f}",
        f"= {square(12.0, 800.0) * (1.2 + 2.5 / 3) ** 2 / 4:.3f} MPa",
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
