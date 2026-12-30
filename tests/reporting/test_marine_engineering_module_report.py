# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks and delivery integrity of the marine_engineering module report (#7849).

Engineering expectations come from H1 to H6 in section 5. The inextensible
grounded catenary is solved here independently of the package. A separate
serialization check compares saved precision with the public screen.
"""
import copy
import importlib.util
import json
import math
from pathlib import Path

import numpy as np
import pytest
from scipy.optimize import brentq

from digitalmodel.common import validate

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_marine_engineering_module_report.py"
REPORT = ROOT / "docs/reports/modules/marine_engineering"
DEPTH, LENGTH, W, R, PRE, LOAD = 200.0, 1000.0, 1500.0, 30.0, 1.0e6, 4.0e5
RISE = DEPTH - 10.0
MBL = 8_000_000.0
BAD_NUMBERS = [
    True, np.bool_(False), np.ma.masked, np.nan, np.inf, None, np.timedelta64(1, "s"),
    np.datetime64("2026-01-01"), 0j, "bad", "90",
]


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
    # Same 50 mm half-step as the screen, applied to the independent H2 law.
    step = 0.05
    stiffness = (intact(d + step) - intact(d - step)) / (2 * step)
    return h0, x0, d, d3, stiffness


def assert_hand_values(data):
    """Check four finite line states, signed offsets and nonnegative SI magnitudes."""
    h0, x0, d, d3, stiffness = hand()
    intact = data["intact"]
    for field in ("anchor_radius_m", "worst_case_min_safety_factor", "f1_one_sided_anchor_radius_m",
                  "f1_one_sided_offset_m", "f1_one_sided_min_safety_factor", "f1_one_sided_zero_load_residual_N",
                  "f1_one_sided_warning_count", "balanced_zero_load_residual_N"):
        validate.non_negative(field, data[field])
    for field in ("L3_fairlead_tension_N", "min_safety_factor", "stiffness_along_load_N_per_m"):
        validate.non_negative(field, intact[field])
    # H1: pretension sets H0 = T - w h and the anchor radius R + X0.
    zero = validate.non_negative_values("zero_load_horizontal_tension_N", data["zero_load_horizontal_tension_N"])
    assert zero == pytest.approx([h0] * 4, rel=1e-8)
    assert data["anchor_radius_m"] == pytest.approx(R + x0, rel=1e-7)
    # H2: intact offset along the load and the windward-anchored line's tension.
    assert validate.finite("offset_x_m", intact["offset_x_m"]) == pytest.approx(d, rel=1e-5)
    assert abs(validate.finite("offset_y_m", intact["offset_y_m"])) < 1e-6
    t3 = h_of_span(x0 + d) + W * RISE
    assert intact["governing_line"] == "L3"
    assert intact["L3_fairlead_tension_N"] == pytest.approx(t3, rel=1e-8)
    assert intact["min_safety_factor"] == pytest.approx(MBL / t3, rel=1e-8)
    assert intact["stiffness_along_load_N_per_m"] == pytest.approx(stiffness, rel=1e-7)
    # H3: per-line identities T - H = w h, T = hypot(H, w * suspended length).
    spans = {"L1": x0 - d, "L2": math.hypot(x0, d), "L3": x0 + d, "L4": math.hypot(x0, d)}
    assert sorted(row["line"] for row in intact["lines"]) == sorted(spans)
    for row in intact["lines"]:
        t = validate.positive("T", row["T"])
        h = validate.positive("H", row["H"])
        grounded = validate.in_range("grounded", row["grounded"], 0, LENGTH)
        assert h == pytest.approx(h_of_span(spans[row["line"]]), rel=1e-8)
        assert t - h == pytest.approx(W * RISE, rel=1e-6)
        assert t == pytest.approx(math.hypot(h, W * (LENGTH - grounded)), rel=1e-8)
    assert validate.non_negative("force_polygon_residual_N", data["force_polygon_residual_N"]) <= 1e-3
    # H4: L3 lost; L1 goes slack and the two side lines hold the load.
    assert data["worst_line_to_lose"] == "L3"
    assert validate.finite("l3_removed_offset_x_m", data["l3_removed_offset_x_m"]) == pytest.approx(d3, rel=1e-5)
    assert data["l3_removed_L1_slack"] is True
    assert x0 - d3 < LENGTH - RISE
    side_tension = h_of_span(math.hypot(x0, d3)) + W * RISE
    assert data["worst_case_min_safety_factor"] == pytest.approx(MBL / side_tension, rel=1e-8)
    # F1 (fixed in revision B): the one-sided spread still passes its own anchors,
    # and is now flagged. H5: zero-offset resultant H0 * |sum of unit vectors|.
    assert data["f1_one_sided_offset_m"] > data["f1_one_sided_anchor_radius_m"]
    azimuths = [math.radians(a) for a in (0.0, 10.0, 20.0, 30.0)]
    # Check both force components at the independently solved one-sided offset (m).
    dx, dy = 1737.3111589156, 373.0365733974
    forces = []
    tensions = []
    for az in azimuths:
        vx, vy = x0 * math.cos(az) - dx, x0 * math.sin(az) - dy
        span = math.hypot(vx, vy)
        h = h_of_span(span)
        forces.append((h * vx / span, h * vy / span))
        tensions.append(h + W * RISE)
    assert math.hypot(LOAD + sum(x for x, _ in forces), sum(y for _, y in forces)) < 1e-3
    assert data["f1_one_sided_anchor_radius_m"] == pytest.approx(R + x0, rel=1e-7)
    assert data["f1_one_sided_offset_m"] == pytest.approx(math.hypot(dx, dy), rel=1e-8)
    assert data["f1_one_sided_min_safety_factor"] == pytest.approx(MBL / max(tensions), rel=1e-8)
    resultant = h0 * math.hypot(sum(map(math.cos, azimuths)), sum(map(math.sin, azimuths)))
    assert data["f1_one_sided_zero_load_residual_N"] == pytest.approx(resultant, rel=1e-6)
    assert data["f1_one_sided_balanced"] is False
    assert data["f1_one_sided_intact_lines_past_anchor"] == ["L1", "L2", "L3", "L4"]
    assert data["f1_one_sided_warning_count"] >= 2
    assert data["balanced_warnings"] == []
    assert data["balanced_zero_load_residual_N"] <= 1e-3
    assert_calm_hand_values(data["calm_buoy_fatigue"])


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


def test_public_functions_match_hand_values(tmp_path):
    assert_hand_values(builder().calculate(tmp_path / "calc"))


def test_delivered_results_match_hand_values():
    assert_hand_values(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


@pytest.fixture(scope="module")
def calculated(tmp_path_factory):
    return builder().calculate(tmp_path_factory.mktemp("spread"))


@pytest.mark.parametrize(("field", "value"), [
    ("offset_x_m", 6.0),
    ("offset_y_m", 1.0),
    ("anchor_radius_m", 1006.513),
    ("L3_fairlead_tension_N", 1_000_000.0),
    ("min_safety_factor", 99.0),
    ("worst_case_min_safety_factor", 99.0),
    ("l3_removed_offset_x_m", 100.0),
    ("l3_removed_L1_slack", False),
    ("worst_line_to_lose", "L1"),
    ("stiffness_along_load_N_per_m", 0.0),
    ("governing_line", "L1"),
    ("lines", []),
    ("lines", ["L1", "L2", "L3"]),
    ("lines", ["L1", "L2", "L3", "L3"]),
    ("lines", ["L1", "L2", "L3", "L4", "L4"]),
    ("f1_one_sided_min_safety_factor", 99.0),
    ("f1_one_sided_offset_m", 2000.0),
    ("f1_one_sided_anchor_radius_m", 1006.513),
])
def test_regenerated_wrong_value_fails_hand_checks(tmp_path, monkeypatch, calculated, field, value):
    module = builder()
    data = copy.deepcopy(calculated)
    target = data if field in data else data["intact"]
    if field == "lines":
        rows = {row["line"]: row for row in target[field]}
        value = [rows[name] for name in value]
    target[field] = value
    monkeypatch.setattr(module, "calculate", lambda scratch: data)
    module.build(tmp_path / "scratch", tmp_path / "out")
    with pytest.raises(AssertionError):
        assert_hand_values(json.loads((tmp_path / "out/results.json").read_text(encoding="utf-8")))


@pytest.mark.parametrize("extra_N", [0.0014, 0.0008])
def test_force_balance_uses_unrounded_tensions(tmp_path, monkeypatch, extra_N):
    from digitalmodel.marine_ops.marine_engineering.mooring_analysis import spread_mooring_screen

    original = spread_mooring_screen.screen

    def perturbed(inputs):
        result = original(inputs)
        result["intact"]["lines"][0]["horizontal_tension_N"] += extra_N
        return result

    monkeypatch.setattr(spread_mooring_screen, "screen", perturbed)
    if extra_N > 0.001:
        with pytest.raises(ValueError, match="force_polygon_residual_N"):
            builder().calculate(tmp_path)
    else:
        result = builder().calculate(tmp_path)
        assert result["force_polygon_residual_N"] == pytest.approx(extra_N, abs=1e-7)


@pytest.mark.parametrize(("section", "phrase"), [
    (10, "2-37a/b"),
    (10, "zero-friction limit"),
    (10, "2-38 defines the grounded length"),
    (10, "§2.2 assumed"),
    (3, "inextensible solution is an approximation"),
    (6, "H3 identities at 1e-6 and 1e-8"),
    (7, "13 significant digits"),
    (7, "<td>Intact stiffness along the load</td><td>66432.616</td>"),
    (7, "<td>Intact fairlead tension, line L3</td><td>1229913.886</td>"),
])
def test_published_basis_and_precision(section, phrase):
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    body = page.split(f'<h2 id="s{section}">', 1)[1].split("<h2", 1)[0]
    assert phrase in body


def test_evidence_preserves_solver_precision():
    from digitalmodel.marine_ops.marine_engineering.mooring_analysis.spread_mooring_screen import screen

    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    raw = screen(builder().spread())
    assert data["intact"]["stiffness_along_load_N_per_m"] == float(
        f"{raw['intact_stiffness_along_load_N_per_m']:.13g}")
    for saved, line in zip(data["intact"]["lines"], raw["intact"]["lines"], strict=True):
        assert saved["T"] == float(f"{line['fairlead_tension_N']:.13g}")
        assert saved["H"] == float(f"{line['horizontal_tension_N']:.13g}")
        assert saved["grounded"] == float(f"{line['grounded_length_m']:.13g}")


@pytest.mark.parametrize("bad", BAD_NUMBERS)
def test_spread_refuses_bad_azimuths(bad):
    with pytest.raises((TypeError, ValueError), match="azimuths"):
        builder().spread([0, bad, 180, 270])


@pytest.mark.parametrize("angles", [[], [0, 90, 180], np.ma.masked_all(4), np.full(4, np.nan)])
def test_spread_requires_four_present_azimuths(angles):
    with pytest.raises((TypeError, ValueError), match="azimuths"):
        builder().spread(angles)


@pytest.mark.parametrize("bad", BAD_NUMBERS)
def test_hand_checks_require_a_real_cross_load_offset(calculated, bad):
    data = copy.deepcopy(calculated)
    data["intact"]["offset_y_m"] = bad
    with pytest.raises((TypeError, ValueError), match="offset_y_m"):
        assert_hand_values(data)


@pytest.mark.parametrize("bad", BAD_NUMBERS)
def test_sections_refuse_invalid_decision_values(calculated, bad):
    data = copy.deepcopy(calculated)
    data["intact"]["min_safety_factor"] = bad
    with pytest.raises((TypeError, ValueError), match="min_safety_factor"):
        builder().sections(data)


def test_sections_require_complete_zero_load_column(calculated):
    data = copy.deepcopy(calculated)
    data["zero_load_horizontal_tension_N"] = np.ma.masked_all(4)
    with pytest.raises((TypeError, ValueError), match="zero_load_horizontal_tension_N"):
        builder().sections(data)


def test_sections_refuse_a_fully_missing_tension_column(calculated):
    data = copy.deepcopy(calculated)
    for row in data["intact"]["lines"]:
        row.pop("H")
    with pytest.raises((TypeError, ValueError), match="H"):
        builder().sections(data)


def test_numpy_integer_inputs_keep_display_precision(calculated):
    module = builder()
    assert module.spread(np.arange(0, 360, 90, dtype=np.int64)) == module.spread()
    data = copy.deepcopy(calculated)
    data["zero_load_horizontal_tension_N"] = np.full(4, 715000, dtype=np.uint32)
    assert "<td>715000.000</td>" in module.sections(data)[6]


def test_scratch_inside_checkout_is_refused():
    with pytest.raises(ValueError, match="outside the checkout"):
        builder().calculate(ROOT / "scratch-in-checkout")


def test_delivery_rebuilds_byte_identical_with_valid_links(tmp_path):
    module = builder()
    module.kit.check_delivery(module.SPEC, module.build, tmp_path)


def test_rendered_hand_steps_match_independent_values():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    section = page.split('<h2 id="s5">', 1)[1].split('<h2 id="s6">', 1)[0]
    h0, x0, d, d3, stiffness = hand()
    for text in (
        "H0 = 1 000 000 − 1500 × 190 = 715 000 N",
        f"X0 = {x0:.3f} m",
        f"d = {d:.3f} m",
        f"MBL/T = {MBL / (h_of_span(x0 + d) + W * RISE):.3f}",
        f"K = {stiffness:.2f} N/m",
        f"d = {d3:.3f} m",
        f"MBL/T = {MBL / (h_of_span(math.hypot(x0, d3)) + W * RISE):.3f}",
        "A = 2π × 84² / 4 = 11 083.539 mm²",
    ):
        assert text in section, text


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
