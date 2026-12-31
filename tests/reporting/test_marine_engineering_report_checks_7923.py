# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Revision K checks of the marine_engineering module report (#7923).

These checks extend the hand checks H1 to H6 of the bound report test
(``test_marine_engineering_module_report.py``): all four line states, the
minimum safety factors, the stiffness, the unrounded force balance, the
published basis and the saved solver precision. They live in this file because
the manifest binds the report test byte for byte and the reviewed revision on
main (fcba79c8) must keep holding those bytes (#9643). The manifest does not
bind this file. The hand law and its constants are reused from the bound test,
which solves the inextensible grounded catenary independently of the package.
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
BOUND_TEST = ROOT / "tests/reporting/test_marine_engineering_module_report.py"


def _bound_test():
    spec = importlib.util.spec_from_file_location("marine_engineering_report_bound_test", BOUND_TEST)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


bound = _bound_test()
builder, h_of_span = bound.builder, bound.h_of_span
REPORT, LENGTH, W, RISE, LOAD = bound.REPORT, bound.LENGTH, bound.W, bound.RISE, bound.LOAD
R = bound.R
MBL = 8_000_000.0
BAD_NUMBERS = [
    True, np.bool_(False), np.ma.masked, np.nan, np.inf, None, np.timedelta64(1, "s"),
    np.datetime64("2026-01-01"), 0j, "bad", "90",
]


def hand():
    """H1, H2 and H4 of the bound test, plus the intact stiffness (N/m)."""
    h0, x0, d, d3 = bound.hand()

    def intact(dx):
        s = math.hypot(x0, dx)
        return h_of_span(x0 + dx) - h_of_span(x0 - dx) + 2 * h_of_span(s) * dx / s - LOAD

    # Same 50 mm half-step as the screen, applied to the independent H2 law.
    step = 0.05
    stiffness = (intact(d + step) - intact(d - step)) / (2 * step)
    return h0, x0, d, d3, stiffness


def assert_hand_values(data):
    """Check four finite line states, signed offsets and nonnegative SI magnitudes, then H1 to H6."""
    h0, x0, d, d3, stiffness = hand()
    intact = data["intact"]
    for field in ("anchor_radius_m", "worst_case_min_safety_factor", "f1_one_sided_anchor_radius_m",
                  "f1_one_sided_offset_m", "f1_one_sided_min_safety_factor", "f1_one_sided_zero_load_residual_N",
                  "f1_one_sided_warning_count", "balanced_zero_load_residual_N"):
        validate.non_negative(field, data[field])
    for field in ("L3_fairlead_tension_N", "min_safety_factor", "stiffness_along_load_N_per_m"):
        validate.non_negative(field, intact[field])
    zero = validate.non_negative_values("zero_load_horizontal_tension_N", data["zero_load_horizontal_tension_N"])
    assert zero == pytest.approx([h0] * 4, rel=1e-8)
    validate.finite("offset_x_m", intact["offset_x_m"])
    assert abs(validate.finite("offset_y_m", intact["offset_y_m"])) < 1e-6
    t3 = h_of_span(x0 + d) + W * RISE
    assert intact["governing_line"] == "L3"
    assert intact["L3_fairlead_tension_N"] == pytest.approx(t3, rel=1e-8)
    assert intact["min_safety_factor"] == pytest.approx(MBL / t3, rel=1e-8)
    assert intact["stiffness_along_load_N_per_m"] == pytest.approx(stiffness, rel=1e-7)
    # H3 for every line: H from the independent law at its own span.
    spans = {"L1": x0 - d, "L2": math.hypot(x0, d), "L3": x0 + d, "L4": math.hypot(x0, d)}
    assert sorted(row["line"] for row in intact["lines"]) == sorted(spans)
    for row in intact["lines"]:
        validate.positive("T", row["T"])
        h = validate.positive("H", row["H"])
        validate.in_range("grounded", row["grounded"], 0, LENGTH)
        assert h == pytest.approx(h_of_span(spans[row["line"]]), rel=1e-8)
    validate.non_negative("force_polygon_residual_N", data["force_polygon_residual_N"])
    # H4: L1 is slack and the two side lines govern.
    validate.finite("l3_removed_offset_x_m", data["l3_removed_offset_x_m"])
    assert x0 - d3 < LENGTH - RISE
    side_tension = h_of_span(math.hypot(x0, d3)) + W * RISE
    assert data["worst_case_min_safety_factor"] == pytest.approx(MBL / side_tension, rel=1e-8)
    # F1: both force components at the independently solved one-sided offset (m).
    azimuths = [math.radians(a) for a in (0.0, 10.0, 20.0, 30.0)]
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
    bound.assert_hand_values(data)


def test_public_functions_match_extended_hand_values(calculated):
    assert_hand_values(calculated)


def test_delivered_results_match_extended_hand_values():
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
    (7, "10 significant digits"),
    (7, "<td>Intact stiffness along the load</td><td>66432.616</td>"),
    (7, "<td>Intact fairlead tension, line L3</td><td>1229913.886</td>"),
])
def test_published_basis_and_precision(section, phrase):
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    body = page.split(f'<h2 id="s{section}">', 1)[1].split("<h2", 1)[0]
    assert phrase in body


def test_evidence_preserves_solver_precision():
    """results.json keeps 10 significant digits of each solver result and no round-off below the limits."""
    from digitalmodel.marine_ops.marine_engineering.mooring_analysis.spread_mooring_screen import screen

    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    raw = screen(builder().spread())
    assert data["intact"]["stiffness_along_load_N_per_m"] == float(
        f"{raw['intact_stiffness_along_load_N_per_m']:.10g}")
    for saved, line in zip(data["intact"]["lines"], raw["intact"]["lines"], strict=True):
        assert saved["T"] == float(f"{line['fairlead_tension_N']:.10g}")
        assert saved["H"] == float(f"{line['horizontal_tension_N']:.10g}")
        assert saved["grounded"] == float(f"{line['grounded_length_m']:.10g}")
    assert data["force_polygon_residual_N"] == 0.0
    assert data["balanced_zero_load_residual_N"] == 0.0
    assert data["intact"]["offset_y_m"] == 0.0


def _solver_floats(value, path=""):
    if isinstance(value, dict):
        for key, item in value.items():
            yield from _solver_floats(item, f"{path}/{key}")
    elif isinstance(value, list):
        for index, item in enumerate(value):
            yield from _solver_floats(item, f"{path}[{index}]")
    elif isinstance(value, float) and value != 0.0:
        yield path, value


def test_stored_digits_are_clear_of_platform_round_off(calculated):
    """Each stored solver float lies at least 1e-12 (relative) from a 10-digit rounding boundary.

    Platform round-off seen in CI is about 1e-14 relative in the line forces,
    so a rebuild on another platform stores the same bytes.
    """
    module = builder()
    skip = {"inputs", "calm_buoy_fatigue", "force_polygon_residual_N", "balanced_zero_load_residual_N"}
    checked = 0
    for key, value in calculated.items():
        if key in skip:
            continue
        for path, number in _solver_floats(value, key):
            if path == "intact/offset_y_m":
                continue
            unit = 10.0 ** (math.floor(math.log10(abs(number))) - (module.STORED_DIGITS - 1))
            margin = abs((abs(number) / unit) % 1.0 - 0.5) * unit / abs(number)
            assert margin > 1e-12, (path, number, margin)
            checked += 1
    assert checked >= 20


def test_stored_values_round_to_the_table(calculated):
    stored = builder().stored(calculated)
    for raw, kept in ((calculated["intact"]["stiffness_along_load_N_per_m"], stored["intact"]["stiffness_along_load_N_per_m"]),
                      (calculated["intact"]["L3_fairlead_tension_N"], stored["intact"]["L3_fairlead_tension_N"])):
        assert f"{kept:.3f}" == f"{raw:.3f}"
    assert f"{stored['intact']['stiffness_along_load_N_per_m']:.3f}" == "66432.616"
    assert f"{stored['intact']['L3_fairlead_tension_N']:.3f}" == "1229913.886"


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
    assert module.spread(np.arange(0, 360, 90, dtype=np.int32)) == module.spread()
    data = copy.deepcopy(calculated)
    data["zero_load_horizontal_tension_N"] = np.full(4, 715000, dtype=np.uint32)
    assert "<td>715000.000</td>" in module.sections(data)[6]


def test_rendered_safety_factor_and_stiffness_steps_match_independent_values():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    section = page.split('<h2 id="s5">', 1)[1].split('<h2 id="s6">', 1)[0]
    _, x0, d, d3, stiffness = hand()
    for text in (
        f"MBL/T = {MBL / (h_of_span(x0 + d) + W * RISE):.3f}",
        f"K = {stiffness:.2f} N/m",
        f"MBL/T = {MBL / (h_of_span(math.hypot(x0, d3)) + W * RISE):.3f}",
    ):
        assert text in section, text


@pytest.mark.parametrize("field", ["force_polygon_residual_N", "balanced_zero_load_residual_N", "offset_y_m"])
@pytest.mark.parametrize("bad", BAD_NUMBERS)
def test_stored_refuses_bad_rounded_fields(calculated, field, bad):
    data = copy.deepcopy(calculated)
    (data["intact"] if field == "offset_y_m" else data)[field] = bad
    with pytest.raises((TypeError, ValueError), match=field):
        builder().stored(data)


@pytest.mark.parametrize("bad", [np.nan, np.inf, 1 + 2j, np.timedelta64(1, "s")])
def test_stored_refuses_nonfinite_solver_values(calculated, bad):
    data = copy.deepcopy(calculated)
    data["intact"]["lines"][0]["T"] = bad
    with pytest.raises((TypeError, ValueError)):
        builder().stored(data)


@pytest.mark.parametrize("residual", [np.int32(0), np.float32(0.0005), 0.001])
def test_stored_accepts_numpy_residuals(calculated, residual):
    data = copy.deepcopy(calculated)
    data["force_polygon_residual_N"] = residual
    assert builder().stored(data)["force_polygon_residual_N"] == round(float(residual), 3)
