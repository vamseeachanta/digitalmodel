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

import numpy as np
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
        data["combined_utilization"] = 0.3286  # Plausible positive value, still wrong.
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


def _f3_text():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    text = "".join(builder().sections(data))
    start = text.index("<p>F3 (open).")
    return text[start:text.index("<p>F4 (", start)]


def test_f3_quotes_match_the_documentation_in_source():
    """Every “quoted” documentation text in the F3 paragraph is in the source today."""
    import re

    sources = "".join(
        (ROOT / "src/digitalmodel/structural/structural_analysis" / name).read_text(encoding="utf-8")
        for name in ("buckling.py", "cli.py", "README.md")
    )
    quotes = re.findall(r"“([^”]+)”", _f3_text())
    assert quotes, "F3 paragraph quotes no documentation text"
    for quote in quotes:
        assert quote in sources, quote


def test_f3_claims_match_the_plate_check():
    """F3: sigma_y does not move the utilization or passes; it is listed as not evaluated."""
    from digitalmodel.structural.structural_analysis.buckling import PlateBucklingAnalyzer
    from digitalmodel.structural.structural_analysis.models import STEEL_S355, PlateGeometry

    analyzer = PlateBucklingAnalyzer(STEEL_S355)
    plate = PlateGeometry(2400.0, 800.0, 12.0)
    base = analyzer.check_plate_buckling(plate, 100.0, 0.0, 30.0, 1.15)
    for sigma_y in (150.0, -50.0, np.int32(150), np.float32(150.0)):
        res = analyzer.check_plate_buckling(plate, 100.0, sigma_y, 30.0, 1.15)
        assert res.utilization == base.utilization
        assert tuple(res.not_evaluated) == ("sigma_y",)
        # The Python result still passes on sigma_x and tau alone (#6739).
        assert res.passes is True and res.passes == base.passes
    assert tuple(base.not_evaluated) == ()
    paragraph = _f3_text()
    assert "rather than as a pass" not in paragraph
    assert "Only the CLI reports" in paragraph and "<code>passes</code>" in paragraph
    assert "sigma_y_carried_by_girder=True" in paragraph and "ValueError" in paragraph
    assert f"{base.utilization:.6f}" in paragraph
    assert "not_evaluated" in paragraph and "NOT ESTABLISHED" in paragraph
    assert "disagree" not in paragraph


@pytest.mark.parametrize("bad", [True, np.bool_(True), 0, -1, 6739.0, float("nan"), None, "", "<script>"])
def test_issue_link_refuses_non_issue_numbers(bad):
    with pytest.raises(ValueError):
        builder().kit_issue(bad)


@pytest.mark.parametrize("number", [1, 10**100, np.int32(6739)])
def test_issue_link_accepts_positive_integers(number):
    assert builder().kit_issue(number) == (
        f'<a href="https://github.com/vamseeachanta/digitalmodel/issues/{number}">#{number}</a>'
    )


def test_f3_panel_without_girder_flag_refuses_sigma_y():
    """F3 says check_panel refuses a nonzero sigma_y without the girder flag."""
    from digitalmodel.structural.structural_analysis.models import STEEL_S355
    from digitalmodel.structural.structural_analysis.panel_buckling import (
        StiffenedPanelBucklingAnalyzer,
        StiffenedPanelGeometry,
        StiffenerGeometry,
    )

    stiffener = StiffenerGeometry(web_height=200.0, web_thickness=10.0,
                                  flange_width=0.0, flange_thickness=0.0,
                                  spacing=800.0, section_type="flatbar")
    panel = StiffenedPanelGeometry(plate_length=2400.0, plate_thickness=12.0,
                                   stiffener=stiffener)
    analyzer = StiffenedPanelBucklingAnalyzer(STEEL_S355)
    for sigma_y in (50.0, np.int32(50)):
        with pytest.raises(ValueError):
            analyzer.check_panel(panel, sigma_x=100.0, sigma_y=sigma_y, tau=30.0)
    res = analyzer.check_panel(panel, sigma_x=100.0, sigma_y=50.0, tau=30.0,
                               sigma_y_carried_by_girder=True)
    assert "sigma_y" in tuple(res.not_evaluated)


def test_f3_grillage_passes_depends_on_sigma_y():
    """F3: sigma_y enters the grillage transverse-frame mode, so passes can flip."""
    from digitalmodel.structural.structural_analysis.grillage_buckling import (
        GrillageBucklingAnalyzer,
        GrillageGeometry,
    )
    from digitalmodel.structural.structural_analysis.models import STEEL_S355
    from digitalmodel.structural.structural_analysis.panel_buckling import StiffenerGeometry

    longitudinal = StiffenerGeometry(web_height=250.0, web_thickness=12.0,
                                     flange_width=100.0, flange_thickness=15.0,
                                     spacing=800.0, section_type="tee")
    transverse = StiffenerGeometry(web_height=150.0, web_thickness=8.0,
                                   flange_width=0.0, flange_thickness=0.0,
                                   spacing=2400.0, section_type="flatbar")
    grillage = GrillageGeometry(7200.0, 4800.0, 12.0, longitudinal, transverse)
    analyzer = GrillageBucklingAnalyzer(STEEL_S355)
    base = analyzer.check_grillage(grillage, 60.0, sigma_y=0.0, tau=10.0)
    assert base.passes is True and tuple(base.not_evaluated) == ()
    # Transverse flat bar and plate: A = 30000 mm², I = 10153872 mm⁴.
    # EN 1993-1-1 6.3.1.2 curve c, pinned over 4800 mm, gamma_M = 1.15.
    lam = 4800 / math.pi * math.sqrt(FY * 30000 / (E * 10153872))
    phi = (1 + 0.49 * (lam - 0.2) + lam**2) / 2
    resistance = FY / (1.15 * (phi + math.sqrt(phi**2 - lam**2)))
    for sigma_y in (50.0, np.int32(50)):
        res = analyzer.check_grillage(grillage, 60.0, sigma_y=sigma_y, tau=10.0)
        assert res.passes is False
        assert res.utilization == pytest.approx(50 / resistance, **EXACT)
        assert tuple(res.not_evaluated) == ("sigma_y",)
        # The plate-field mode still ignores sigma_y.
        assert res.plate_utilization == base.plate_utilization
    with pytest.raises(ValueError):
        analyzer.check_grillage(grillage, 60.0, sigma_y=float("nan"), tau=10.0)
    paragraph = _f3_text()
    assert "transverse-frame mode" in paragraph and "stiffener-tripping mode" in paragraph
    assert "assess_panel_uniform_loss" in paragraph
    # The grillage and panel passes are not described as sigma_x and tau alone.
    for sentence in paragraph.split(". "):
        if "from σ_x and τ alone" in sentence:
            assert "grillage" not in sentence and "panel" not in sentence, sentence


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


def test_report_revision_matches_reviewed_sources():
    module = builder()
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    reviewed = manifest["reviewed_sources"]
    assert set(reviewed) == set(module.SPEC.sources)
    changed = sorted(p for p in reviewed if reviewed[p] != manifest["sources"][p])
    assert changed == manifest["changed_since_review"] == [
        "src/digitalmodel/structural/structural_analysis/buckling.py",
        "src/digitalmodel/structural/structural_analysis/grillage_buckling.py",
    ]
    try:
        module.kit.check_reviewed_revision(module.SPEC, dict(manifest, sources=reviewed))
    except LookupError as exc:
        pytest.skip(str(exc))  # The pinned commit is absent in a shallow checkout.


@pytest.mark.parametrize("bad", [math.nan, math.inf, None, True, np.bool_(False), "1", "", [], 0, -1, 10**400])
def test_sections_refuse_invalid_worked_results(bad):
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    with pytest.raises(ValueError, match="plate_utilization"):
        builder().sections(dict(data, plate_utilization=bad))


def test_sections_refuse_negative_combined_result():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    with pytest.raises(ValueError, match="combined_utilization"):
        builder().sections(dict(data, combined_utilization=-0.3286))


def test_sections_refuse_missing_results():
    with pytest.raises(ValueError, match="von_mises_MPa"):
        builder().sections({})


def test_f4_axial_example_matches_current_routes():
    """S355, equal Euler loads, EN 1993-1-1 6.3.1.2 curve b on both axes."""
    from digitalmodel.structural.structural_analysis import MemberCapacityChecker, STEEL_S355

    checker = MemberCapacityChecker(STEEL_S355)
    args = (1.5e6, 0, 0, 6000, 5e5, 2e5, 3e6, 3e6)
    screen = checker.check_combined_loading(*args)
    assert screen.passes and screen.details["chi"] == 1
    assert screen.utilization == pytest.approx(1500 / 2130, **EXACT)
    lam = math.sqrt(2130 / 3000)
    phi = (1 + 0.34 * (lam - 0.2) + lam**2) / 2
    chi = 1 / (phi + math.sqrt(phi**2 - lam**2))
    for route in (None, "annex_b"):
        result = checker.check_combined_loading(
            *args, buckling_curve_y="b", buckling_curve_z="b", interaction=route,
        )
        assert result.details["chi"] == pytest.approx(chi, **EXACT)
        assert result.utilization == pytest.approx(1500 / (2130 * chi), **EXACT)
        assert not result.passes
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    sections = builder().sections(data)
    assert "F4 (closed on the annex_b route" in sections[7]
    assert f"utilization {screen.utilization:.3f} (pass)" in sections[7]
    assert f"λ̄ = {lam:.3f}, χ = {chi:.3f} and utilization {result.utilization:.3f} (fail)" in sections[7]
    assert "should then gain" not in sections[8]


def test_evidence_identifies_secondary_checks():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    evidence = builder().sections(data)[9]
    assert "ANYbuckling" in evidence and "Metku" in evidence
    assert "assumed" in evidence and "not established" in evidence
    assert "“" not in evidence and "”" not in evidence


def test_column_compression_magnitude():
    from digitalmodel.structural.structural_analysis import ColumnBucklingAnalyzer, STEEL_S355

    check = ColumnBucklingAnalyzer(STEEL_S355).check_column_buckling
    assert check(1.2e6, 6000, 2e7, 5000).utilization == pytest.approx(1200 / 1098.113)
    with pytest.raises(ValueError, match="axial_force"):
        check(-1.2e6, 6000, 2e7, 5000)


def test_column_cap_in_equation():
    from digitalmodel.structural.structural_analysis import ColumnBucklingAnalyzer, STEEL_S355

    column = ColumnBucklingAnalyzer(STEEL_S355).check_column_buckling(2180e3, 6000, 2e7, 440)
    assert column.utilization == pytest.approx(2180 / 2130)
    assert "χ = min(1, 1/(Φ + √(Φ² − λ̄²)))" in (REPORT / "index.html").read_text()


def test_factored_linear_screen():
    from digitalmodel.structural.structural_analysis import MemberCapacityChecker, STEEL_S355

    result = MemberCapacityChecker(STEEL_S355).check_combined_loading(
        500e3, -125e6, 0, 6000, 5e5, 2e5, 5e6, 4e6, gamma_m1=1.10,
    )
    assert result.utilization == pytest.approx(1.10 * (500 / 2130 + 125 / 177.5))
    assert "γ_M1 [N/(χ N_Rk) + |M_y|/M_y,Rk + |M_z|/M_z,Rk]" in (REPORT / "index.html").read_text()


def test_short_plate_equation():
    from digitalmodel.structural.structural_analysis import (
        PlateBucklingAnalyzer, PlateGeometry, STEEL_S355,
    )

    result = PlateBucklingAnalyzer(STEEL_S355).check_plate_buckling(
        PlateGeometry(length=400, width=800, thickness=6), 0, tau=140, gamma_m=1.15,
    )
    assert result.utilization == pytest.approx(0.938737)
    assert "4 + 5.34(b/a)² for a &lt; b" in (REPORT / "index.html").read_text()
