# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks and delivery integrity of the marine_engineering module report (#7849).

Expected values are the hand calculations H1 to H8 of the report, section 5,
never builder output. The line law is the closed-form inextensible grounded
catenary (Irvine 1981), solved here independently of the package.
"""
import copy
import importlib.util
import json
import math
from pathlib import Path

import pytest
from scipy.optimize import brentq

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_marine_engineering_module_report.py"
REPORT = ROOT / "docs/reports/modules/marine_engineering"
DEPTH, LENGTH, W, R, PRE, LOAD = 200.0, 1000.0, 1500.0, 30.0, 1.0e6, 4.0e5
RISE = DEPTH - 10.0


def builder():
    spec = importlib.util.spec_from_file_location("marine_engineering_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def h_of_span(x):
    """Horizontal tension of the grounded inextensible catenary; 0 when the line is slack."""
    if x <= LENGTH - RISE:
        return 0.0

    def span_of(h):
        a = h / W
        s = math.sqrt(RISE**2 + 2 * RISE * a)
        return LENGTH - s + a * math.asinh(s / a)

    return brentq(lambda h: span_of(h) - x, 1e-9, W * (LENGTH**2 - RISE**2) / (2 * RISE), xtol=1e-9)


def hand():
    h0 = PRE - W * RISE
    x0 = brentq(lambda x: h_of_span(x) - h0, LENGTH - RISE + 0.1, 960.0)

    def intact(d):
        s = math.hypot(x0, d)
        return h_of_span(x0 + d) - h_of_span(x0 - d) + 2 * h_of_span(s) * d / s - LOAD

    def l3_lost(d):
        s = math.hypot(x0, d)
        return LOAD + h_of_span(x0 - d) - 2 * h_of_span(s) * d / s

    d = brentq(intact, 1e-6, 10.0, xtol=1e-10)
    d3 = brentq(l3_lost, 100.0, 200.0, xtol=1e-10)
    return h0, x0, d, d3


def assert_hand_values(data):
    h0, x0, d, d3 = hand()
    # H1: pretension sets H0 = T - w h and the anchor radius R + X0.
    assert data["zero_load_horizontal_tension_N"] == pytest.approx([h0] * 4, rel=1e-8)
    assert data["anchor_radius_m"] == pytest.approx(R + x0, rel=1e-7)
    # H2: intact offset along the load and the windward-anchored line's tension.
    intact = data["intact"]
    assert intact["offset_x_m"] == pytest.approx(d, rel=1e-5)
    assert abs(intact["offset_y_m"]) < 1e-6
    assert intact["L3_fairlead_tension_N"] == pytest.approx(h_of_span(x0 + d) + W * RISE, rel=1e-5)
    # H3: per-line identities T - H = w h, T = hypot(H, w * suspended length).
    for row in intact["lines"]:
        assert row["T"] - row["H"] == pytest.approx(W * RISE, rel=1e-6)
        assert row["T"] == pytest.approx(math.hypot(row["H"], W * (LENGTH - row["grounded"])), rel=1e-8)
    assert data["force_polygon_residual_N"] <= 1e-3
    # H4: L3 lost; L1 goes slack and the two side lines hold the load.
    assert data["worst_line_to_lose"] == "L3"
    assert data["l3_removed_offset_x_m"] == pytest.approx(d3, rel=1e-5)
    assert data["l3_removed_L1_slack"] is True
    # F1 (fixed in revision B): the one-sided spread still passes its own anchors,
    # and is now flagged. H5: zero-offset resultant H0 * |sum of unit vectors|.
    assert data["f1_one_sided_offset_m"] > data["f1_one_sided_anchor_radius_m"]
    azimuths = [math.radians(a) for a in (0.0, 10.0, 20.0, 30.0)]
    resultant = h0 * math.hypot(sum(map(math.cos, azimuths)), sum(map(math.sin, azimuths)))
    assert data["f1_one_sided_zero_load_residual_N"] == pytest.approx(resultant, rel=1e-6)
    assert data["f1_one_sided_balanced"] is False
    assert data["f1_one_sided_intact_lines_past_anchor"] == ["L1", "L2", "L3", "L4"]
    assert data["f1_one_sided_warning_count"] >= 2
    assert data["balanced_warnings"] == []
    assert data["balanced_zero_load_residual_N"] <= 1e-3
    assert_calm_hand_values(data["calm_buoy_fatigue"])
    assert_environmental_hand_values(data["environmental_loading"])


def assert_calm_hand_values(calm):
    """H6: Miner damage of a constant-amplitude history, worked by hand.

    Ten full cycles of 200 kN (L1) and 100 kN (L2) in 100 s, 84 mm studless
    chain, N = 6.0e10 S**-3 (curve intercept and slope as held in
    mooring_fatigue.curves), two-bar area 2 pi d**2 / 4, the history repeated
    for 20 years of 365.25 days.
    """
    inputs = calm["inputs"]
    assert inputs["minimum_tension_kN"] == 1000.0
    assert inputs["tension_ranges_kN"] == {"L1": 200.0, "L2": 100.0}
    assert "mean_tension_kN" not in inputs
    area = 2.0 * math.pi * 84.0**2 / 4.0
    assert calm["nominal_area_mm2"] == pytest.approx(area, rel=1e-12)
    design_life_s = 20.0 * 365.25 * 24.0 * 3600.0
    for line, range_kN in (("L1", 200.0), ("L2", 100.0)):
        stress = range_kN * 1000.0 / area
        damage = 10.0 / (6.0e10 * stress**-3) * design_life_s / 100.0
        row = calm["lines"][line]
        assert row["stress_range_MPa"] == pytest.approx(stress, rel=1e-12)
        assert row["damage"] == pytest.approx(damage, rel=1e-9)
        assert row["fatigue_life_years"] == pytest.approx(20.0 / damage, rel=1e-9)
        assert row["inspection_interval_years"] == pytest.approx(20.0 / damage / 3.0, rel=1e-9)
        assert row["design_life_exceeded"] is (damage > 1.0)
    # m = 3: halving the range divides the damage by 8.
    assert calm["lines"]["L1"]["damage"] / calm["lines"]["L2"]["damage"] == pytest.approx(8.0, rel=1e-9)
    # F3 to F5 (fixed by #8289): each probe is refused, none returns a number.
    assert calm["refusals"] == {
        "history_damage_negative_area": "ValueError",
        "history_damage_nan_area": "ValueError",
        "history_damage_unpaired_counts": "ValueError",
        "miner_nan_cycles": "ValueError",
        "miner_negative_cycles": "ValueError",
        "sn_curve_nan_range": "ValueError",
        "legacy_unsourced_curve": "ValueError",
    }


def assert_environmental_hand_values(env):
    """H7/H8 from the public moored-vessel benchmark's synthetic linear laws.

    Oh, Ham & Ku (2020), Eqs. (5)–(8), as cited by cases.yaml. LOA = LBP
    is assumed here. Eq. (7) refers surge to length times draft.
    """
    assert env["refusals"] == dict.fromkeys(
        ("wind_speed", "current_speed", "draft", "heading", "displacement"), "ValueError")
    for label, wind, hw, speed, hc in (("H7", 30, 45, 1, 90), ("H8", 0, 0, 1.5, 45)):
        row = env[label]
        assert row["displacement_t"] == 150000
        assert row["geometry"] == {
            "loa": 320, "beam": 58, "draft": 20, "frontal_area_wind": 1000,
            "lateral_area_wind": 5000, "frontal_area_current": 6400, "lateral_area_current": 6400,
        }
        assert row["conditions"] == {
            "wind_speed": wind, "wind_direction": hw, "current_speed": speed,
            "current_direction": hc, "air_density": 1.225, "water_density": 1025,
        }
        for key, h in (("coefficients", hw), ("current_coefficients", hc)):
            assert row[key] == pytest.approx({
                "heading": h, "table_heading": h, "displacement": 150000, "CXw": 1 - h / 90, "CXc": 1 - h / 90,
                "CYw": h / 180, "CMw": 0.1 - h / 900, "CYc": h / 180 * 1.15, "CMc": 0.05,
            }, rel=1e-12)
        qw = 1.225 * wind**2 / 2
        qc_area = 1025 * speed**2 / 2 * 320 * 20
        wind_load = (qw * 1000 * (1 - hw / 90), qw * 5000 * hw / 180,
                     qw * 5000 * 320 * (0.1 - hw / 900))
        current_load = (qc_area * (1 - hc / 90), qc_area * hc / 180 * 1.15, qc_area * 320 * 0.05)
        for key, w, c in zip(("fx", "fy", "mz"), wind_load, current_load):
            assert row[f"wind_{key}"] == pytest.approx(w, rel=1e-9)
            assert row[f"current_{key}"] == pytest.approx(c, rel=1e-9)
            assert row[f"total_{key}"] == pytest.approx(w + c, rel=1e-9)

    # Public reference values in benchmarks/moored_vessel_loads/cases.yaml.
    assert env["H7"]["case"] == "ocimf-total-wind-45-current-90"
    assert env["H7"]["total_fy"] == pytest.approx(2_575_062.5, rel=1e-9)
    assert env["H8"]["case"] == "ocimf-current-45deg-1p5ms-default-areas"
    assert env["H8"]["current_fx"] == pytest.approx(3_690_000, rel=1e-9)
    assert env["H8"]["current_fy"] == pytest.approx(2_121_750, rel=1e-9)


@pytest.fixture(scope="module")
def environmental_example():
    import yaml

    from digitalmodel.marine_ops.marine_engineering.environmental_loading import OCIMFDatabase

    module = builder()
    path = ROOT / module.BENCH
    cases = yaml.safe_load((path / "cases.yaml").read_text(encoding="utf-8"))["cases"]
    inputs = next(row["inputs"] for row in cases if row["id"] == module.CASES["H7"])
    return module, OCIMFDatabase(path / module.TABLE), inputs


@pytest.mark.parametrize("field,bad", [
    ("displacement", 99999), ("displacement", 200001), ("displacement", True),
    ("wind_direction", -1), ("wind_direction", "45"), ("current_direction", 181),
    ("current_direction", math.nan), ("current_direction", None), ("wind_speed", -1),
    ("current_speed", math.inf), ("frontal_area_wind", None), ("lateral_area_wind", False),
    ("air_density", 0), ("water_density", "1025"), ("draft", -1), ("beam", None),
])
def test_environmental_example_refuses_invalid_input(environmental_example, field, bad):
    module, db, inputs = environmental_example
    with pytest.raises(ValueError, match=field):
        module.environmental_case(db, {**inputs, field: bad})


def test_interpolation_failure_cannot_be_reported_as_zero(environmental_example, monkeypatch):
    module, db, inputs = environmental_example

    def failed_lookup(point):
        raise ValueError("invalid coefficient")

    monkeypatch.setitem(db.interpolators, "CYc", failed_lookup)
    with pytest.raises(UserWarning, match="Interpolation failed for CYc"):
        module.environmental_case(db, inputs)


def test_report_stops_on_benchmark_disagreement(monkeypatch):
    module = builder()
    original = module.environmental_case

    def wrong(db, inputs):
        result = original(db, inputs)
        result["total_fy"] = 0.0
        return result

    monkeypatch.setattr(module, "environmental_case", wrong)
    with pytest.raises(ValueError, match="disagrees with benchmark for total_fy"):
        module.environmental_loading()


def test_wrong_current_lookup_fails_hand_check():
    env = builder().environmental_loading()
    env["H7"]["current_coefficients"] = env["H7"]["coefficients"]
    with pytest.raises(AssertionError):
        assert_environmental_hand_values(env)


def test_public_functions_match_hand_values(tmp_path):
    assert_hand_values(builder().calculate(tmp_path / "calc"))


def test_delivered_results_match_hand_values():
    assert_hand_values(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_regenerated_wrong_value_fails_hand_checks(tmp_path, monkeypatch):
    module = builder()
    original = module.calculate

    def wrong(scratch):
        data = copy.deepcopy(original(scratch))
        data["intact"]["offset_x_m"] = 6.0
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


def test_rendered_hand_steps_match_independent_values():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    section = page.split('<h2 id="s5">', 1)[1].split('<h2 id="s6">', 1)[0]
    h0, x0, d, d3 = hand()
    for text in (
        "H0 = 1 000 000 − 1500 × 190 = 715 000 N",
        f"X0 = {x0:.3f} m",
        f"d = {d:.3f} m",
        f"d = {d3:.3f} m",
        "A = 2π × 84² / 4 = 11 083.539 mm²",
        "2,575,062.5 N", "96,580,000 N·m", "3,690,000 N", "2,121,750 N",
    ):
        assert text in section, text


def test_environmental_report_limits_and_sources():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "OCIMFDatabase.get_coefficients" in page
    assert "EnvironmentalForces.calculate_total_forces" in page
    assert "F7 (open)" in page
    assert "OCIMF compliance are NOT_EVALUATED" in page
    assert "Design limits and margins are NOT_EVALUATED" in page
    assert "H7 total sway</td><td>2575062.500</td><td>N</td><td>[E, B, H7]" in page
    assert "H8 current surge</td><td>3690000.000</td><td>N</td><td>[E, B, H8]" in page
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    for path in ("src/digitalmodel/marine_ops/marine_engineering/environmental_loading/ocimf.py",
                 "benchmarks/moored_vessel_loads/cases.yaml", "benchmarks/moored_vessel_loads/ocimf_linear_table.csv"):
        assert path in manifest["sources"]


def test_regenerated_wrong_calm_damage_fails_hand_checks(tmp_path, monkeypatch):
    module = builder()
    original = module.calculate

    def wrong(scratch):
        data = copy.deepcopy(original(scratch))
        data["calm_buoy_fatigue"]["lines"]["L1"]["damage"] *= 1.01
        return data

    monkeypatch.setattr(module, "calculate", wrong)
    module.build(tmp_path / "scratch", tmp_path / "out")
    with pytest.raises(AssertionError):
        assert_calm_hand_values(
            json.loads((tmp_path / "out/results.json").read_text(encoding="utf-8"))["calm_buoy_fatigue"])


def test_environmental_texts_name_revision_k_and_port_sign_fix():
    """Revision K texts: I is main's fatigue-life change, and #6079 (#5974) reverses port signs."""
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    changelog = (ROOT / "changelog.d/7849-environmental-loading-report.md").read_text(encoding="utf-8")
    assert "in revision K, the <code>environmental_loading</code>" in page
    assert "revision I checks wind" not in changelog and "revision K checks wind" in changelog
    for text in (page, changelog):
        assert "without reversing" not in text
        assert "port-side signs" not in text
    assert "reverse sway and yaw (#6079, #5974)" in page
