# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks and delivery integrity of the pipe_capacity module report (#3323).

Expected values are the hand calculations H1 to H4 of the report, section 5,
never builder output.
"""
import copy
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_pipe_capacity_module_report.py"
REPORT = ROOT / "docs/reports/modules/pipe_capacity"
EXACT = {"rel": 1e-12, "abs": 0}
D = 300.0
STRENGTH = 0.9 * (450.0 + 535.0)


def builder():
    spec = importlib.util.spec_from_file_location("pipe_capacity_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def assert_hand_values(data):
    # H1: thin form at D/t = 20, ln form at D/t = 12.
    assert data["rp1111_strength_MPa"] == pytest.approx(886.5, **EXACT)
    assert data["rp1111_burst_MPa"]["15"] == pytest.approx(0.9 * STRENGTH * 15 / 285, **EXACT)
    assert data["rp1111_burst_MPa"]["25"] == pytest.approx(0.45 * STRENGTH * math.log(300 / 250), **EXACT)
    # H2: 30 MPa in the thin regime, 60 MPa in the ln regime; each returns its pressure.
    r = 30 / (0.9 * STRENGTH)
    assert data["rp1111_required_wall_mm"]["30"] == pytest.approx(r * D / (1 + r), **EXACT)
    assert data["rp1111_required_wall_mm"]["60"] == pytest.approx(
        D / 2 * (1 - math.exp(-60 / (0.45 * STRENGTH))), **EXACT)
    assert data["rp1111_round_trip_MPa"]["30"] == pytest.approx(30.0, **EXACT)
    assert data["rp1111_round_trip_MPa"]["60"] == pytest.approx(60.0, **EXACT)
    # H3: modified Barlow, thin form at D/t = 30 and 32.4.
    assert data["barlow_burst_MPa"] == pytest.approx(21.6, **EXACT)
    assert data["barlow_required_wall_mm"] == pytest.approx(20 * 300 / 648, **EXACT)
    # H4: probe k (t/D)^3 = P, k = 0.7 x 2E/(1 - nu^2); bisection tolerance 1e-10 in pressure.
    k = 0.7 * 2 * 200000 / (1 - 0.3**2)
    assert data["collapse_inverse_wall_mm"] == pytest.approx(D * (10 / k) ** (1 / 3), rel=1e-9, abs=0)
    assert data["collapse_round_trip_MPa"] == pytest.approx(10.0, rel=1e-9, abs=0)
    assert data["collapse_round_trip_MPa"] >= 10.0
    # F1: a negative wall and a wall of OD/2 are refused.
    assert data["f1_refused_walls_mm"] == [-10.0, 150.0]


def test_public_functions_match_hand_values(tmp_path):
    assert_hand_values(builder().calculate(tmp_path / "calc"))


def test_delivered_results_match_hand_values():
    assert_hand_values(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_regenerated_wrong_value_fails_hand_checks(tmp_path, monkeypatch):
    module = builder()
    original = module.calculate

    def wrong(scratch):
        data = copy.deepcopy(original(scratch))
        data["barlow_required_wall_mm"] = 9.0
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
    """Section 5 of the rendered page; each printed step is rounded from H1 to H4."""
    section = page.split('<h2 id="s5">', 1)[1].split('<h2 id="s6">', 1)[0]
    r = 30 / (0.9 * STRENGTH)
    t30 = r * D / (1 + r)
    r60 = 60 / (0.9 * STRENGTH)
    thin60 = r60 * D / (1 + r60)
    t60 = D / 2 * (1 - math.exp(-60 / (0.45 * STRENGTH)))
    k = 0.7 * 2 * 200000 / (1 - 0.3**2)
    expected = [
        f"0.9 × 886.5 × 15/285 = {0.9 * STRENGTH * 15 / 285:.3f} MPa",
        f"0.45 × 886.5 × ln(300/250) = {0.45 * STRENGTH * math.log(300 / 250):.3f} MPa",
        f"30/{0.9 * STRENGTH:g} = {r:.7f}, t = {t30:.3f} mm, D/t = {D / t30:.1f}",
        f"thin solution {thin60:.2f} mm has D/t = {D / thin60:.1f}",
        f"= {t60:.3f} mm, D/t = {D / t60:.2f}",
        f"2 × 10 × 324/300 = {2 * 10 * 324 / 300:.1f} MPa",
        f"20 × 300/(2 × 324) = {20 * 300 / 648:.3f} mm, D/t = {648 / 20:.1f}",
        f"= {k:,.1f} MPa".replace(",", " "),
        f"= {D * (10 / k) ** (1 / 3):.3f} mm",
    ]
    for text in expected:
        assert text in section, text


def test_rendered_hand_steps_match_independent_values():
    hand_steps((REPORT / "index.html").read_text(encoding="utf-8"))


def test_misrounded_hand_step_fails_the_step_check():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    with pytest.raises(AssertionError):
        hand_steps(page.replace("15/285 = 41.992 MPa", "15/285 = 41.993 MPa"))


def test_factored_pressure_is_not_called_the_rp1111_burst_pressure():
    """[B] takes f_d (SMYS + SMUS), so it returns f_d x P_b, not the minimum burst P_b.

    300 mm pipe, SMYS + SMUS = 985 MPa: the unfactored Eqs. (4)/(5) give
    0.90 x 985 x 15/285 = 46.657895 MPa and 0.45 x 985 x ln(300/250) = 80.814030 MPa;
    only f_d = 0.9 times those gives the package outputs 41.992105 and 72.732627 MPa.
    """
    assert 0.90 * 985 * 15 / 285 == pytest.approx(46.657895, abs=5e-7)
    assert 0.45 * 985 * math.log(300 / 250) == pytest.approx(80.814030, abs=5e-7)
    assert 0.9 * 46.657895 == pytest.approx(41.992105, abs=5e-7)
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for label in ("RP 1111 burst, t = 15 mm", "RP 1111 burst, t = 25 mm", "RP 1111 burst of that wall",
                  "API RP 1111 burst 41", "return their design pressure", "as coded: P_b = 0.45 f_d"):
        assert label not in page, label
    for label in ("f_d × P_b, t = 15 mm", "f_d × P_b, t = 25 mm", "synthetic targets",
                  "46.658 MPa", "80.814 MPa"):
        assert label in page, label


def test_printed_barlow_jump():
    from digitalmodel.structural.pipe_capacity.burst_regime import barlow_required_wall

    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert barlow_required_wall(300, 324, 20, 33) == math.nextafter(15, math.inf)
    assert "strictly above 15.000 mm" in page
    assert "32.4 MPa" in page and "34.105 MPa" in page


def test_printed_cited_results():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "cited collapse pressure [psi] and minimum wall [in]" in page
    assert "citation lookups only" not in page


def test_pressure_reference_scope_in_report():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "evaluable positive residual wall" in page
    assert "collapse reports zero on either pressure basis" in page


def test_fourth_edition_equation_mapping_is_assumed():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "Sec. 4.3.1, Eqs. (4) and (5) is assumed pending licensed verification" in page
    assert page.count("4.3.1") == 1


def test_pipe_report_requires_finite_worked_values():
    import numpy as np

    module = builder()
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    for value in (math.nan, math.inf, None, True, np.bool_(True), np.ma.masked,
                  np.timedelta64(1, "D"), np.datetime64("2026-01-01"), 1j, "bad"):
        data["rp1111_burst_MPa"]["15"] = value
        with pytest.raises((TypeError, ValueError), match="RP 1111"):
            module.sections(data)
    data["rp1111_burst_MPa"]["15"] = np.int32(42)
    assert "42.000 MPa" in module.sections(data)[0]
