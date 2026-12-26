# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks and delivery integrity of the structural_analysis buckling report (#3311).

Expected values are the hand calculations H1 to H5 of the report, section 5,
never builder output.
"""
import copy
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_structural_analysis_buckling_module_report.py"
REPORT = ROOT / "docs/reports/modules/structural_analysis_buckling"
EXACT = {"rel": 1e-12, "abs": 0}
FY, FU, E, NU = 355.0, 510.0, 210000.0, 0.3


def builder():
    spec = importlib.util.spec_from_file_location("structural_analysis_buckling_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def assert_hand_values(data):
    # H1: von Mises and maximum shear of (100, -50, 30) MPa.
    assert data["von_mises_MPa"] == pytest.approx(math.sqrt(20200.0), **EXACT)
    assert data["max_shear_MPa"] == pytest.approx(math.hypot(75.0, 30.0), rel=1e-9)
    # H2: k = 4, elastic branch; k_tau = 5.34 + 4/9 with tau_y = fy / sqrt(3).
    sigma_e = 4 * math.pi**2 * E / (12 * (1 - NU**2)) * (12 / 800) ** 2
    assert data["plate_elastic_MPa"] == pytest.approx(sigma_e, **EXACT)
    assert data["plate_critical_MPa"] == pytest.approx(sigma_e, **EXACT)
    tau_e = (5.34 + 4 / 9) / 4 * sigma_e
    tau_y = FY / math.sqrt(3)
    tau_cr = tau_y * (1 - tau_y / (4 * tau_e))
    assert data["plate_utilization"] == pytest.approx(100 * 1.15 / sigma_e + (30 * 1.15 / tau_cr) ** 2, **EXACT)
    # H3: EN 1993-1-1 6.3.1.2, curve b.
    lam = (5000 / math.sqrt(2e7 / 6000)) / (math.pi * math.sqrt(E / FY))
    phi = 0.5 * (1 + 0.34 * (lam - 0.2) + lam**2)
    chi = 1 / (phi + math.sqrt(phi**2 - lam**2))
    assert data["column_design_stress_MPa"] == pytest.approx(chi * FY, **EXACT)
    assert data["column_utilization"] == pytest.approx(1e6 / (chi * 6000 * FY), **EXACT)
    # Printed to five decimals in H3: 0.91065 (exact 0.9106532095).
    assert data["column_utilization"] == pytest.approx(0.91065, abs=5e-6)
    # H4: net section 0.9 x 5000 x 510 / 1.25 = 1836 kN governs.
    assert data["tension_capacity_N"] == pytest.approx(1.836e6, **EXACT)
    assert data["tension_governing"] == "net_section"
    assert data["tension_utilization"] == pytest.approx(1.5e6 / 1.836e6, **EXACT)
    # H5: |M_y| counts; 500/2130 + 100/177.5.
    assert data["combined_utilization"] == pytest.approx(5e5 / (6000 * FY) + 1e8 / (5e5 * FY), **EXACT)
    assert data["combined_passes"] is True
    # F1: an unknown curve is refused.
    assert data["f1_refused"] == ["curve e"]


def test_public_functions_match_hand_values(tmp_path):
    assert_hand_values(builder().calculate(tmp_path / "calc"))


def test_delivered_results_match_hand_values():
    assert_hand_values(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_regenerated_wrong_value_fails_hand_checks(tmp_path, monkeypatch):
    module = builder()
    original = module.calculate

    def wrong(scratch):
        data = copy.deepcopy(original(scratch))
        data["combined_utilization"] = -0.3286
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


def hand_steps(page):
    """Section 5 of the rendered page; each printed step is rounded from H1 to H5."""
    section = page.split('<h2 id="s5">', 1)[1].split('<h2 id="s6">', 1)[0]
    sigma_e = 4 * math.pi**2 * E / (12 * (1 - NU**2)) * (12 / 800) ** 2
    tau_e = (5.34 + 4 / 9) / 4 * sigma_e
    tau_y = FY / math.sqrt(3)
    tau_cr = tau_y * (1 - tau_y / (4 * tau_e))
    u_sigma, u_tau = 100 * 1.15 / sigma_e, (30 * 1.15 / tau_cr) ** 2
    i = math.sqrt(2e7 / 6000)
    lam = (5000 / i) / (math.pi * math.sqrt(E / FY))
    phi = 0.5 * (1 + 0.34 * (lam - 0.2) + lam**2)
    chi = 1 / (phi + math.sqrt(phi**2 - lam**2))
    expected = [
        f"√20 200 = {math.sqrt(20200):.3f} MPa",
        f"= {25 + math.hypot(75, 30):.3f} and −{math.hypot(75, 30) - 25:.3f} MPa",
        f"maximum shear {math.hypot(75, 30):.3f} MPa",
        f"(12/800)² = {sigma_e:.3f} MPa",
        f"τ_e = (k_τ/4) σ_e = {tau_e:.3f} MPa; τ_y = {tau_y:.3f} MPa",
        f"= {tau_cr:.3f} MPa",
        f"100 × 1.15/{sigma_e:.3f} + (30 × 1.15/{tau_cr:.3f})² = {u_sigma:.6f} + {u_tau:.6f} = {u_sigma + u_tau:.6f}",
        f"i = √(2 × 10⁷/6000) = {i:.3f} mm; λ̄ = {5000 / i:.3f}/{math.pi * math.sqrt(E / FY):.3f} = {lam:.5f}",
        f"= {phi:.5f}; χ = {chi:.5f}; χ f_y = {chi * FY:.3f} MPa",
        f"10⁶/(6000 × 355 × χ) = {1e6 / (6000 * FY * chi):.5f}",
        f"1500/1836 = {1500 / 1836:.5f}",
        f"500/2130 + 100/177.5 = {500 / 2130:.5f} + {100 / 177.5:.5f} = {500 / 2130 + 100 / 177.5:.5f}",
    ]
    for text in expected:
        assert text in section, text


def test_rendered_hand_steps_match_independent_values():
    hand_steps((REPORT / "index.html").read_text(encoding="utf-8"))


def test_misrounded_hand_step_fails_the_step_check():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    with pytest.raises(AssertionError):
        hand_steps(page.replace("= 0.91065.", "= 0.91064."))


def test_page_describes_all_combined_routes_6740():
    """#6740: the page bound to capacity.py names all three code references."""
    from digitalmodel.structural.structural_analysis.capacity import (
        COMBINED_CURVE_REFERENCE, COMBINED_INTERACTION_REFERENCE, COMBINED_SCREEN_REFERENCE,
    )
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for label in (COMBINED_SCREEN_REFERENCE, COMBINED_CURVE_REFERENCE,
                  COMBINED_INTERACTION_REFERENCE):
        assert label in page, label
    assert "F4 (open)" not in page
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    assert any(c["revision"] == "C" and "#6740" in c["change"] for c in changes)


def test_combined_inventory_and_axial_limit():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    inventory = page.split('<h2 id="s2">')[1].split('<h2 id="s3">')[0]
    for option in ("buckling_curve_y", "buckling_curve_z", "interaction", "section",
                   "C_my", "C_mz", "gamma_m0"):
        assert option in inventory
    assert "axial_buckling" in page
