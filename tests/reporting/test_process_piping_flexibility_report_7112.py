# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""H18 and the F15 to F17 refusals in the process_piping report (#7112).

Kept apart from test_process_piping_module_report.py because that file is a
bound source of the report: editing it would change the digest the reviewed
revision must hold. The expected values below are hand calculations written
out here, not values read back from the module.
"""
import importlib.util
import json
import math
import re
import sys
from datetime import datetime, timedelta
from pathlib import Path

import numpy as np
import pytest

ROOT = Path(__file__).resolve().parents[2]
REPORT = ROOT / "docs/reports/modules/process_piping"
SCRIPT = ROOT / "scripts/reports/build_process_piping_module_report.py"
REL = 1e-9


def builder():
    spec = importlib.util.spec_from_file_location("process_piping_report_r", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def hand_h18():
    """H18 by hand: NPS 6, 7.11 mm wall, 20 barg, 20 to 150 C, 30 m run, legs 6 m and 3 m."""
    d, wall, c, mill = 0.1683, 7.11e-3, 1.5e-3, 0.125
    p, s, y = 2.0e6, 138e6, 0.4
    t = p * d / (2 * (s + p * y))
    available = wall * (1 - mill) - c
    mawp = 2 * s * available / (d - 2 * y * available)
    growth = 30.0 * 1.2e-5 * (150.0 - 20.0)
    sa = 1.0 * (1.25 * 138e6 + 0.25 * 130e6)
    e = 200e9
    inner = d - 2 * wall
    inertia = math.pi * (d**4 - inner**4) / 64
    legs = {}
    for length in (6.0, 3.0):
        stress = 3 * e * d * growth / length**2
        legs[length] = {
            "bending_stress_range_mpa": stress / 1e6,
            "utilisation": stress / sa,
            "anchor_force_kn": 12 * e * inertia * growth / length**3 / 1e3,
        }
    return {
        "pressure_design_thickness_mm": t * 1e3,
        "minimum_nominal_thickness_mm": (t + c) / (1 - mill) * 1e3,
        "mawp_barg": mawp / 1e5,
        "free_thermal_growth_mm": growth * 1e3,
        "allowable_stress_range_mpa": sa / 1e6,
        "required_leg_length_m": math.sqrt(3 * e * d * growth / sa),
        "legs": legs,
        "simplified_criterion_value": 168.3 * (24_000 * 1.2e-5 * 130) / (30.0 - 24.0) ** 2,
    }


def check(screen):
    hand = hand_h18()
    for key in ("pressure_design_thickness_mm", "minimum_nominal_thickness_mm", "mawp_barg",
                "free_thermal_growth_mm", "allowable_stress_range_mpa",
                "simplified_criterion_value"):
        assert screen[key] == pytest.approx(hand[key], rel=REL), key
    assert [leg["leg_length_m"] for leg in screen["legs"]] == [6.0, 3.0]
    for leg in screen["legs"]:
        expected = hand["legs"][leg["leg_length_m"]]
        for key, value in expected.items():
            assert leg[key] == pytest.approx(value, rel=REL), (leg["leg_length_m"], key)
        assert leg["required_leg_length_m"] == pytest.approx(hand["required_leg_length_m"], rel=REL)
    assert [leg["adequate"] for leg in screen["legs"]] == [True, False]
    assert screen["governing_leg_length_m"] == 3.0
    assert screen["nominal_wall_adequate"] is True
    assert screen["simplified_criterion_satisfied"] is True
    assert screen["formal_analysis_required"] is False


def test_delivered_results_match_h18():
    results = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    check(results["flexibility"]["screen"])


def test_fresh_run_matches_h18():
    from digitalmodel.process_piping.pipe_flexibility import pipe_flexibility_screen

    inputs = builder().INPUTS["flexibility"]
    check(pipe_flexibility_screen(**inputs))


def test_findings_f15_to_f17_are_refused():
    """F15 to F17 are fixed in revision S: each probe is now a ValueError."""
    flex = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))["flexibility"]
    findings = flex["findings"]
    assert findings["f15_subnormal_leg"].startswith("ValueError") and "underflow" in findings["f15_subnormal_leg"]
    assert findings["f16_huge_leg"].startswith("ValueError") and "overflow" in findings["f16_huge_leg"]
    assert findings["f17_string_legs"].startswith("ValueError: leg_lengths_m")
    assert findings["f17_bool_leg"].startswith("ValueError: leg_lengths_m")
    assert findings == builder().calculate_flexibility()["flexibility"]["findings"]


def test_report_names_revisions_r_and_s_and_h18():
    html = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "pipe_flexibility.py" in html
    assert "[H18]" in html
    assert "168.3 × 37.44/(30 − 24)² = 175.032 &lt; 213.2" in html
    assert "3 m leg still fails" in html
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    revisions = [c["revision"] for c in changes]
    # Later revisions (U: after-merge read of #7623) may follow T.
    assert revisions[revisions.index("R"):revisions.index("R") + 3] == ["R", "S", "T"]
    assert "F17 (fixed)" in html and "(open)" not in html


def test_h18_leg_calculation_has_force_units_and_grouped_stress():
    html = (REPORT / "index.html").read_text(encoding="utf-8")
    length = hand_h18()["required_leg_length_m"]
    assert "4.725864 × 10⁹ N;" in html
    assert f"√[4.725864 × 10⁹ / (205 × 10⁶)] ≈ {length:.6f} m" in html


def test_h18_growth_row_names_temperature_rise():
    html = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "Free thermal growth, 30 m at ΔT = 130 °C" in html


def test_h18_method_reproduces_worked_decisions():
    html = (REPORT / "index.html").read_text(encoding="utf-8")
    method = html.split('id="s4"')[1].split('id="s5"')[0].split("[X]")[1].split("</p>")[0]
    calculations = html.split('id="s5"')[1].split('id="s6"')[0]
    assert "[H18]" in calculations
    worked = calculations.split("[H18]")[1].split("</p>")[0]
    screen = json.loads((REPORT / "results.json").read_text())["flexibility"]["screen"]
    # Substitute the movement named by the method into the printed criterion.
    symbol = re.search(r"criterion D\[mm\] ([δy])\[mm\]/\(L − U\)²", method)[1]
    movement = {}
    for name, length in (("δ", "30,000"), ("y", "24,000")):
        expression = f"{name} = {length} × 1.2 × 10⁻⁵ × 130 = "
        movement[name] = float(worked.split(expression)[1].split(" mm")[0])
        assert movement[name] == pytest.approx(int(length.replace(",", "")) * 1.2e-5 * 130)
    criterion = 168.3 * movement[symbol] / (30 - 24)**2
    assert criterion == pytest.approx(screen["simplified_criterion_value"])
    assert f"168.3 × {movement[symbol]}/(30 − 24)² = {criterion:.3f} &lt; 213.2" in worked
    assert criterion < 213.2 and screen["simplified_criterion_satisfied"] is True
    assert "y = U α ΔT" in method and "δ = L α ΔT" in method
    assert "S = 3 E D δ/ℓ²" in method and "12 E I δ/ℓ³" in method
    for leg in screen["legs"]:
        length = leg["leg_length_m"]
        stress = 3 * 200_000 * 168.3 * movement["δ"] / (length * 1000)**2
        assert f"{length:g} m leg: S = 4.725864 × 10⁹/{length**2:g} = {stress:.3f} MPa" in worked
        assert leg["adequate"] is (stress <= 205)
    assert screen["governing_utilisation"] == pytest.approx(525.096 / 205)
    assert "3 m leg still fails" in worked


@pytest.mark.parametrize("label, unit", [
    ("Flexibility minimum ordered wall", "mm"),
    ("Required guided-cantilever leg", "m"),
])
def test_h18_printed_minimum_passes_and_one_step_less_fails(label, unit):
    from digitalmodel.process_piping.pipe_flexibility import pipe_flexibility_screen

    html = (REPORT / "index.html").read_text(encoding="utf-8")
    inputs = json.loads((REPORT / "results.json").read_text())["inputs"]["flexibility"]
    table = html.split('id="s7"')[1].split('id="s8"')[0]
    value = float(table.split(f"<td>{label}</td><td>")[1].split("</td>")[0])
    lower = round(value - 0.001, 3)
    if unit == "mm":
        for wall, expected in ((value, True), (lower, False)):
            result = pipe_flexibility_screen(**dict(inputs, wall_thickness_mm=wall))
            assert result["nominal_wall_adequate"] is expected, wall
        limit = hand_h18()["minimum_nominal_thickness_mm"]
    else:
        for length, expected in ((value, True), (lower, False)):
            result = pipe_flexibility_screen(**dict(inputs, leg_lengths_m=[length]))
            assert result["legs"][0]["adequate"] is expected, result["governing_utilisation"]
        limit = hand_h18()["required_leg_length_m"]
    assert lower < limit <= value
    assert f"<td>≈ {limit:.3f}</td><td>{unit}</td>" in table
    context = html.split('id="s2"')[1].split('id="s3"')[0]
    worked = html.split('id="s5"')[1].split('id="s6"')[0].split("[H18]")[1].split("</p>")[0]
    for paragraph in (context, worked):
        assert f"at least {value:.3f} {unit}" in paragraph
    assert f"≈ {limit:.3f} {unit}" in context


def test_h18_screen_note_gives_a_passing_leg():
    from digitalmodel.process_piping.pipe_flexibility import pipe_flexibility_screen

    data = json.loads((REPORT / "results.json").read_text())
    inputs = data["inputs"]["flexibility"]
    for screen in (data["flexibility"]["screen"], pipe_flexibility_screen(**inputs)):
        advised = float(re.search(r"at least ([\d.]+) m", " ".join(screen["notes"]))[1])
        check_leg = pipe_flexibility_screen(**dict(inputs, leg_lengths_m=[advised]))
        assert check_leg["governing_utilisation"] <= 1
        assert advised == 4.802


def test_h18_f15_normal_leg_underflows_when_squared():
    html = (REPORT / "index.html").read_text(encoding="utf-8")
    findings = html.split('id="s8"')[1].split('id="s9"')[0]
    history = {c["revision"]: c["change"] for c in json.loads((REPORT / "changes.json").read_text())}
    assert 1e-200 > sys.float_info.min and (1e-200)**2 == 0
    assert 0 < (1e-160)**2 < sys.float_info.min
    assert "10⁻²⁰⁰ m is a normal" in findings and "subnormal L²" in findings
    assert "1e-200 m is a normal" in history["R"]


def test_h18_f16_distinguishes_square_and_cube():
    html = (REPORT / "index.html").read_text(encoding="utf-8")
    findings = html.split('id="s8"')[1].split('id="s9"')[0]
    history = {c["revision"]: c["change"] for c in json.loads((REPORT / "changes.json").read_text())}
    with pytest.raises(OverflowError):
        (1e300)**2
    assert (1e110)**2 == 1e220
    with pytest.raises(OverflowError):
        (1e110)**3
    assert "10³⁰⁰ m overflowed L²" in findings
    assert "10¹¹⁰ m overflowed L³" in findings
    assert "1e300 m overflowed L²" in history["S"]
    assert "1e110 m overflowed L³" in history["S"]
    probes = builder().calculate_flexibility()["flexibility"]["findings"]
    for key, power in (("f16_huge_leg", "squared"), ("f16_cube_overflow", "cubed")):
        assert f"leg_length_m {power} overflows" in probes[key]
        assert probes[key] in findings


def test_h18_sections_validate_sizes_before_rounding():
    module = builder()
    data = json.loads((REPORT / "results.json").read_text())
    screen = data["flexibility"]["screen"]
    wall, length = "minimum_nominal_thickness_mm", "required_leg_length_m"
    for row, key in [(screen, wall), (screen["legs"][0], length), (screen["legs"][1], length)]:
        original = row[key]
        for bad in (math.nan, math.inf, 0, -1, None, True, np.bool_(True), np.ma.masked,
                    np.timedelta64(3, "m"), np.datetime64("2026-12-26"), timedelta(days=1),
                    datetime(2026, 12, 26), 3 + 0j, "3.1", "bad"):
            row[key] = bad
            with pytest.raises((TypeError, ValueError), match=key):
                module.sections(data)
        row[key] = original
    screen[wall] = np.int32(4)
    for leg in screen["legs"]:
        leg[length] = np.int64(5)
    context = module.sections(data)[1]
    assert "at least 4.000 mm" in context and "at least 5.000 m" in context
    for leg in screen["legs"]:
        leg[length] = None
    with pytest.raises((TypeError, ValueError), match=length):
        module.sections(data)
    for leg in screen["legs"]:
        del leg[length]
    with pytest.raises(KeyError, match=length):
        module.sections(data)


def test_h18_sections_require_the_printed_input_basis():
    module = builder()
    data = json.loads((REPORT / "results.json").read_text())
    inputs = data["inputs"]["flexibility"]
    inputs["leg_lengths_m"] = np.array([6, 3], dtype=np.int32)
    inputs["straight_line_distance_m"] = np.uint64(24)
    assert "175.032" in module.sections(data)[1]
    for key, bad in [
        ("simplified_criterion_constant", None),
        ("straight_line_distance_m", np.timedelta64(24, "m")),
        ("anchor_spacing_m", 24),
        ("leg_lengths_m", [3, 6]),
        ("leg_lengths_m", np.ma.masked_all(2)),
        ("leg_lengths_m", [np.nan, np.nan]),
    ]:
        original = inputs[key]
        inputs[key] = bad
        with pytest.raises((TypeError, ValueError), match=key):
            module.sections(data)
        inputs[key] = original


def test_h18_pressure_ratio_is_p_over_se_from_inputs():
    """P/(SE) = 2.0 MPa/(138 MPa × 1.0) = 0.01449, printed as 0.014."""
    html = (REPORT / "index.html").read_text(encoding="utf-8")
    worked = html.split('id="s5"')[1].split('id="s6"')[0].split("[H18]")[1].split("</p>")[0]
    inputs = json.loads((REPORT / "results.json").read_text())["inputs"]["flexibility"]
    ratio = (inputs["design_pressure_barg"] / 10) / (
        inputs["allowable_stress_mpa"] * inputs["quality_factor"])
    assert ratio == pytest.approx(2.0 / 138, rel=REL)
    assert f"P/(SE) = 2.0/(138 × 1.0) = {ratio:.3f} ≤ 0.385" in worked
    assert "0.014 ≤ 0.385" in worked
    assert "0.057" not in worked
