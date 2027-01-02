# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks and delivery integrity of the structural_analysis beams report (#3311).

Expected values are the closed-form hand calculations H1 to H10 of the report,
section 5, never builder output.
"""
import copy
import hashlib
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_structural_analysis_beams_module_report.py"
REPORT = ROOT / "docs/reports/modules/structural_analysis_beams"
EXACT = {"rel": 1e-12, "abs": 1e-12}
L, EI, W, P = 6.0, 36000.0, 12.0, 10.0
H, EIC = 4.0, 24000.0


def builder():
    spec = importlib.util.spec_from_file_location("structural_analysis_beams_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def hand():
    """Closed forms of section 5."""
    v = {}
    # H1 simple span, uniform load.
    v["simple_reactions_kN"] = [W * L / 2, W * L / 2]
    v["simple_mid_moment_kNm"] = W * L**2 / 8
    v["simple_mid_deflection_m"] = 5 * W * L**4 / (384 * EI)
    v["simple_end_slope_rad"] = W * L**3 / (24 * EI)
    # H2 fixed-fixed.
    v["fixed_end_moments_kNm"] = [-W * L**2 / 12, -W * L**2 / 12]
    v["fixed_mid_moment_kNm"] = W * L**2 / 24
    v["fixed_mid_deflection_m"] = W * L**4 / (384 * EI)
    # H3 propped cantilever, fixed at the left.
    v["propped_reactions_kN"] = [5 * W * L / 8, 3 * W * L / 8]
    v["propped_fixed_moment_kNm"] = -W * L**2 / 8
    # H4 cantilever tip load.
    v["cantilever_root_moment_kNm"] = -P * L
    v["cantilever_tip_deflection_m"] = P * L**3 / (3 * EI)
    v["cantilever_tip_slope_rad"] = P * L**2 / (2 * EI)
    # H5 two equal loaded spans.
    v["continuous_reactions_kN"] = [3 * W * L / 8, 10 * W * L / 8, 3 * W * L / 8]
    v["continuous_support_moment_kNm"] = -W * L**2 / 8
    # H6 pinned portal by virtual work, thrust redundant.
    d10 = -H * W * L**3 / (12 * EI)
    d11 = 2 * H**3 / (3 * EIC) + H**2 * L / EI
    thrust = -d10 / d11
    v["portal_thrust_kN"] = thrust
    v["portal_knee_moment_kNm"] = -thrust * H
    v["portal_mid_moment_kNm"] = W * L**2 / 8 - thrust * H
    # H7 tee, flange at the bottom.
    parts = [(200.0, 20.0, 100.0, 10.0), (10.0, 280.0, 100.0, 160.0)]
    v.update(_combine("tee", parts))
    v["tee_s_top_mm3"] = v["tee_ix_mm4"] / (300.0 - v["tee_centroid_mm"])
    # H8 tee with a 480 mm plate (40 t) on top.
    comp = _combine("composite", parts + [(480.0, 12.0, 100.0, 306.0)])
    v.update(comp)
    # H9 angle.
    ang = [(100.0, 10.0, 50.0, 5.0), (10.0, 140.0, 5.0, 80.0)]
    area = sum(b * h for b, h, _, _ in ang)
    xb = sum(b * h * x for b, h, x, _ in ang) / area
    yb = sum(b * h * y for b, h, _, y in ang) / area
    v["angle_x_mm"], v["angle_y_mm"] = xb, yb
    v["angle_ix_mm4"] = sum(b * h**3 / 12 + b * h * (y - yb) ** 2 for b, h, _, y in ang)
    v["angle_iy_mm4"] = sum(h * b**3 / 12 + b * h * (x - xb) ** 2 for b, h, x, _ in ang)
    v["angle_ixy_mm4"] = sum(b * h * (x - xb) * (y - yb) for b, h, x, y in ang)
    # H10 tube.
    d_out, d_in = 323.9, 323.9 - 2 * 12.7
    v["tube_area_mm2"] = math.pi * (d_out**2 - d_in**2) / 4
    v["tube_ix_mm4"] = math.pi * (d_out**4 - d_in**4) / 64
    return v


def _combine(prefix, parts):
    area = sum(b * h for b, h, _, _ in parts)
    yb = sum(b * h * y for b, h, _, y in parts) / area
    ix = sum(b * h**3 / 12 + b * h * (y - yb) ** 2 for b, h, _, y in parts)
    return {f"{prefix}_area_mm2": area, f"{prefix}_centroid_mm": yb, f"{prefix}_ix_mm4": ix}


def assert_hand_values(data):
    expected = hand()
    for key, value in expected.items():
        assert data[key] == pytest.approx(value, **EXACT), key
    # Conservation: the reactions carry the applied load in every case.
    assert sum(data["simple_reactions_kN"]) == pytest.approx(W * L, **EXACT)
    assert sum(data["propped_reactions_kN"]) == pytest.approx(W * L, **EXACT)
    assert sum(data["continuous_reactions_kN"]) == pytest.approx(2 * W * L, **EXACT)
    assert data["f1_refused"] == ["Span length True", "beam_case magnitude True", "tee width True"]
    assert data["f2_detached_plate_refused"] is True
    assert "f2_detached_plate_ix_mm4" not in data


def test_public_functions_match_hand_values(tmp_path):
    assert_hand_values(builder().calculate(tmp_path / "calc"))


def test_delivered_results_match_hand_values():
    assert_hand_values(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_regenerated_wrong_value_fails_hand_checks(tmp_path, monkeypatch):
    module = builder()
    original = module.calculate

    def wrong(scratch):
        data = copy.deepcopy(original(scratch))
        data["portal_knee_moment_kNm"] = -18.0  # wL^2/24 for a rigid column; wrong here.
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
    """Each printed step of section 5, rounded from the closed forms."""
    section = page.split('<h2 id="s5">', 1)[1].split('<h2 id="s6">', 1)[0]
    v = hand()
    tee_y = v["tee_centroid_mm"]
    comp_y = v["composite_centroid_mm"]
    expected = [
        f"= {v['simple_mid_moment_kNm']:.0f} kN·m",
        f"= {v['simple_mid_deflection_m'] * 1000:.3f} mm",
        f"wL³/(24 EI) = {v['simple_end_slope_rad']:.3f} rad",
        f"wL⁴/(384 EI) = {v['fixed_mid_deflection_m'] * 1000:.3f} mm",
        f"PL³/(3 EI) = 10 × 216/108 000 = {v['cantilever_tip_deflection_m'] * 1000:.0f} mm",
        f"PL²/(2 EI) = {v['cantilever_tip_slope_rad']:.3f} rad",
        f"H = −δ₁₀/δ₁₁ = 0.006/(5/18 000)/4 = {v['portal_thrust_kN']:.1f} kN",
        f"knee moment −Hh = −{-v['portal_knee_moment_kNm']:.1f} kN·m",
        f"54 − 21.6 = {v['portal_mid_moment_kNm']:.1f} kN·m",
        f"ȳ = 488 000/6800 = {tee_y:.3f} mm",
        f"4000 × {tee_y - 10:.3f}²",
        f"2800 × {160 - tee_y:.3f}² = {v['tee_ix_mm4'] / 1e6:.3f} × 10⁶ mm⁴",
        f"S_top = I_x/(300 − ȳ) = {v['tee_s_top_mm3'] / 1e3:.3f} × 10³ mm³",
        f"ȳ = {comp_y:.3f} mm",
        f"6800 × {comp_y - tee_y:.3f}²",
        f"5760 × {306 - comp_y:.3f}² = {v['composite_ix_mm4'] / 1e6:.3f} × 10⁶ mm⁴",
        f"x̄ = {v['angle_x_mm']:.3f} mm, ȳ = {v['angle_y_mm']:.3f} mm",
        f"1000 × {50 - v['angle_x_mm']:.3f} × (−{v['angle_y_mm'] - 5:.3f})",
        f"1400 × (−{v['angle_x_mm'] - 5:.3f}) × {80 - v['angle_y_mm']:.3f} = −{-v['angle_ixy_mm4'] / 1e6:.3f} × 10⁶ mm⁴",
        f"= {v['tube_ix_mm4'] / 1e6:.3f} × 10⁶ mm⁴",
        f"= {v['tube_area_mm2']:,.1f} mm²".replace(",", " "),
    ]
    for text in expected:
        assert text in section, text


def test_rendered_hand_steps_match_independent_values():
    hand_steps((REPORT / "index.html").read_text(encoding="utf-8"))


def test_misrounded_hand_step_fails_the_step_check():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    with pytest.raises(AssertionError):
        hand_steps(page.replace("55.485 × 10⁶", "55.484 × 10⁶"))


def test_f2_plate_is_clear_of_the_web():
    """F2: the plate span 145-195 mm misses the web at 95-105 mm and must be refused."""
    from digitalmodel.structural.structural_analysis.beam_sections import tee

    section = tee(200.0, 300.0, 10.0, 20.0)
    left = (section.width - 50.0) / 2 + 70.0
    assert (left, left + 50.0) == (145.0, 195.0)
    assert left > (200.0 + 10.0) / 2
    with pytest.raises(ValueError, match="overlap"):
        section.with_plate(50.0, 12.0, offset=70.0)


def test_report_revision_matches_reviewed_sources():
    module = builder()
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    # Check the build bytes and the reviewed baseline independently (#8730).
    current = manifest["sources"]
    reviewed = manifest["reviewed_sources"]
    assert set(reviewed) == set(module.SPEC.sources)
    assert sorted(p for p in reviewed if current[p] != reviewed[p]) == manifest["changed_since_review"]
    for path in reviewed:
        assert hashlib.sha256((ROOT / path).read_bytes()).hexdigest() == current[path]
    try:
        module.kit.check_reviewed_revision(module.SPEC, dict(manifest, sources=reviewed))
    except LookupError as exc:
        pytest.skip(str(exc))  # The pinned commit is absent in a shallow checkout.


def test_reviewed_revision_survives_squash_merge():
    """A commit available only on the report branch disappears after squash."""
    module = builder()
    git = module.kit._git
    main = "refs/remotes/origin/main"
    if git("rev-parse", "--is-shallow-repository").stdout.strip() == b"true":
        pytest.skip("shallow checkout cannot prove ancestry")
    if git("rev-parse", "--verify", "--quiet", main).returncode:
        pytest.skip("origin/main is unavailable")
    revision = module.SPEC.reviewed_revision
    ancestor = git("merge-base", "--is-ancestor", revision, main)
    assert ancestor.returncode == 0, f"reviewed revision {revision} is not on origin/main"


@pytest.mark.parametrize("bad", [math.nan, math.inf, None, True, "1", 0, -1])
def test_sections_refuse_invalid_worked_results(bad):
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    with pytest.raises(ValueError, match="tee_ix_mm4"):
        builder().sections(dict(data, tee_ix_mm4=bad))


def test_sections_refuse_missing_f1_probes():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    with pytest.raises(ValueError, match="f1_refused"):
        builder().sections(dict(data, f1_refused=[]))


def test_sections_require_detached_plate_refusal():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    with pytest.raises(ValueError, match="detached"):
        builder().sections(dict(data, f2_detached_plate_refused=False))


@pytest.mark.parametrize("bad", [None, [1, True], [1, math.nan]])
def test_sections_refuse_invalid_end_moments(bad):
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    with pytest.raises(ValueError, match="fixed_end_moments_kNm"):
        builder().sections(dict(data, fixed_end_moments_kNm=bad))
