"""API STD 2RD load-case screen of the worked SCR case against math-only hand checks."""

import importlib.util
import json
import math
from pathlib import Path
import subprocess
import sys
import xml.etree.ElementTree as ET

import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/riser_capability/build_riser_code_check_worked_configurations.py"
INPUT = ROOT / "examples/workflows/riser-worked-configurations/code-check-scr-1000m-8in.yml"
OUTPUT = ROOT / "docs/domains/risers/worked-configurations"
STATIC = OUTPUT / "scr-slwr-results.json"
LABELS = {-50.0: "near", 0.0: "zero", 50.0: "far"}


@pytest.fixture(scope="module")
def builder():
    assert SCRIPT.is_file(), "code-check builder is missing"
    spec = importlib.util.spec_from_file_location("code_check_builder", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


@pytest.fixture(scope="module")
def results(builder):
    return builder.build_results()


def hand_check(row, step, od):
    """Thin-wall burst, transition collapse and linear interaction, math only."""
    t = step["wall_thickness_m"]
    smys, smts, e, nu = 448e6, 531e6, 207e9, 0.3
    inner = od - 2*t
    p_b = 0.45 * (smys + smts) * math.log(od / inner)
    p_net = row["internal_pressure_pa"] - row["external_pressure_pa"]
    p_el = 2 * e * (t/od)**3 / (1 - nu**2)
    p_y = 2 * smys * t / od
    p_c = p_el * p_y / math.sqrt(p_el**2 + p_y**2)
    t_y = smys * math.pi / 4 * (od**2 - inner**2)
    m_y = math.pi / 4 * smys * (od - t)**2 * t
    f_corr = math.sqrt(0.80**2 - (p_net / p_b)**2)
    return {"burst": p_net / (0.80 * p_b), "collapse": row["external_pressure_pa"] / (0.60 * p_c),
            "combined": (abs(row["effective_tension_n"]) / t_y + abs(row["bending_moment_nm"]) / m_y) / f_corr}


def test_pressures_by_hand_arithmetic(results):
    rows = results["rows"]
    touchdown = {(r["internal_pressure_pa"], r["external_pressure_pa"]) for r in rows if r["location"] == "touchdown"}
    hang_off = {(r["internal_pressure_pa"], r["external_pressure_pa"]) for r in rows if r["location"] == "hang-off"}
    assert hang_off == {(20e6, 0.0)}
    (inside, outside), = touchdown
    assert inside == pytest.approx(28_335_652.5, rel=1e-12)  # 20e6 + 850*9.80665*1000
    assert outside == pytest.approx(10_051_816.25, rel=1e-12)  # 1025*9.80665*1000


def test_72_rows_cover_every_wall_offset_scenario_location(results):
    keys = {(r["wall_step"], r["offset"], r["scenario"], r["location"]) for r in results["rows"]}
    assert len(results["rows"]) == len(keys) == 72
    assert {k[1] for k in keys} == {"near", "zero", "far", "cross"}
    assert {k[2] for k in keys} == {"operating", "extreme", "survival"}


def test_engine_matches_math_only_hand_check(results):
    static = next(c for c in json.loads(STATIC.read_text())["cases"] if c["case_id"] == "scr-1000m-8in")
    od = static["inputs"]["pipe"]["outer_diameter_m"]
    multipliers = {"operating": 1.0, "extreme": 1.2, "survival": 1.5}
    for row in results["rows"]:
        step = next(s for s in static["sensitivity"] if s["wall_step"] == row["wall_step"])
        source = next(s for s in step["stress_comparisons"] if row["offset"] == (
            "cross" if isinstance(s["offset_m"], dict) else LABELS[s["offset_m"]]))
        w, h, top = step["submerged_weight_n_m"], source["horizontal_tension_n"], source["top_tension_n"]
        tension, kappa = (top, w*h/top**2) if row["location"] == "hang-off" else (h, w/h)
        inner = od - 2*step["wall_thickness_m"]
        moment = 207e9 * math.pi / 64 * (od**4 - inner**4) * kappa
        factor = multipliers[row["scenario"]]
        assert row["effective_tension_n"] == pytest.approx(factor * tension, rel=1e-12)
        assert row["bending_moment_nm"] == pytest.approx(factor * moment, rel=1e-12)
        expected = hand_check(row, step, od)
        for check, value in expected.items():
            assert row[f"{check}_utilisation"] == pytest.approx(value, rel=1e-12)
        assert row["max_utilisation"] == pytest.approx(max(expected.values()), rel=1e-12)
        assert row["status"] == ("pass" if max(expected.values()) <= 1.0 else "violation")
    assert results["comparator"]["status"] == "pass"


def test_cited_factor_lines_hold_the_factor(builder, results):
    for factor in results["factors"]:
        line = (ROOT / factor["file"]).read_text(encoding="utf-8").splitlines()[factor["line"] - 1]
        assert factor["text"] in line
    applied = {(f["name"], f["value"]) for f in results["factors"] if f["value"] is not None}
    assert {("burst design factor f_d", 0.8), ("collapse design factor f_c", 0.6),
            ("combined base design factor F_d", 0.8)} <= applied


def test_wall_sensitivity_percentages(results):
    rows, steps = results["rows"], results["sensitivity"]
    assert [s["wall_step"] for s in steps] == ["thinner", "base", "thicker"]
    for step in steps:
        governing = max(r["max_utilisation"] for r in rows if r["wall_step"] == step["wall_step"])
        assert step["governing_utilisation"] == governing
    base = steps[1]["governing_utilisation"]
    for step in steps:
        assert step["change_percent"] == pytest.approx(100 * (step["governing_utilisation"] / base - 1), abs=1e-12)


def test_inputs_carry_unit_status_and_source():
    data = yaml.safe_load(INPUT.read_text(encoding="utf-8"))
    entries = [*[v for k, v in data["material"].items() if k != "grade"], data["corrosion_allowance"],
               *data["pressure"].values(), *[v["depth"] for v in data["locations"].values()],
               *[v["load_multiplier"] for v in data["scenarios"].values()], data["utilisation_limit"]]
    assert len(entries) == 15
    for entry in entries:
        assert set(entry) == {"value", "unit", "status", "source"} and entry["status"] in {"cited", "assumed"}


def test_report_and_chart(results):
    report = (OUTPUT / "code-check-scr-1000m.md").read_text(encoding="utf-8")
    for text in ("DNV-ST-F201", "https://github.com/vamseeachanta/digitalmodel/issues/878",
                 "api_std_2rd.py:95", "## Reproduce", "## Run-it-yourself prompt", "18.263"):
        assert text in report
    lines = report.splitlines()
    for i, line in enumerate(lines[:-1]):
        if line.startswith("|") and not lines[i + 1].startswith("|"):
            assert lines[i + 2].startswith("Table "), f"caption missing below table ending at line {i + 1}"
    svg = (OUTPUT / "figures/code-check-scr-1000m-wall-sensitivity.svg").read_text(encoding="utf-8")
    root = ET.fromstring(svg)
    assert "currentColor" in svg and "#" not in svg
    assert len(root.findall(".//{http://www.w3.org/2000/svg}rect")) == 3


def test_net_pressure_above_combined_domain_reports_violation(builder, tmp_path, monkeypatch):
    # 60 MPa at hang-off: thinner wall p_b = 0.45*(448+531) MPa*ln(219.075/187.325) = 68.98 MPa,
    # p_net/p_b = 0.870 > F_d = 0.80, so burst = 60/(0.8*68.98) = 1.087 and combined is unbounded.
    data = yaml.safe_load(INPUT.read_text(encoding="utf-8"))
    data["pressure"]["design_internal_pressure"]["value"] = 60e6
    edited = tmp_path / "code-check.yml"
    edited.write_text(yaml.safe_dump(data), encoding="utf-8")
    monkeypatch.setattr(builder, "INPUT", edited)
    results = builder.build_results()
    row = next(r for r in results["rows"] if r["wall_step"] == "thinner" and r["location"] == "hang-off")
    assert row["burst_utilisation"] == pytest.approx(60e6 / (0.8 * 0.45 * 979e6 * math.log(0.219075 / 0.187325)),
                                                     rel=1e-12)
    assert row["combined_utilisation"] == math.inf and row["status"] == "violation"
    assert results["sensitivity"][0]["governing_utilisation"] == math.inf
    assert results["comparator"]["status"] == "pass"
    assert '"combined_utilisation": "Infinity"' in builder.dump_json(results)
    count = sum(r["status"] == "violation" for r in results["rows"])
    assert f"{count} of 72 rows exceed the limit 1.0" in builder.render_report(results)
    assert len(ET.fromstring(builder.render_svg(results["sensitivity"])).findall(
        ".//{http://www.w3.org/2000/svg}rect")) == 3


def test_check_mode_passes_and_detects_drift(builder, tmp_path):
    completed = subprocess.run([sys.executable, "-B", str(SCRIPT), "--check"], cwd=ROOT,
                               capture_output=True, text=True, check=False)
    assert completed.returncode == 0, completed.stdout + completed.stderr
    outputs = builder.build_outputs()
    assert builder.write_or_check(outputs, root=tmp_path) == 0
    first = tmp_path / next(iter(outputs))
    first.write_text(first.read_text(encoding="utf-8") + " ", encoding="utf-8")
    assert builder.write_or_check(outputs, root=tmp_path, check=True) == 1


@pytest.fixture
def edited_inputs(builder, tmp_path, monkeypatch):
    data = yaml.safe_load(INPUT.read_text(encoding="utf-8"))
    edited = tmp_path / "code-check.yml"
    monkeypatch.setattr(builder, "INPUT", edited)

    def build():
        edited.write_text(yaml.safe_dump(data), encoding="utf-8")
        return builder.build_results()

    return data, build


@pytest.mark.parametrize("field", [
    "material.smys", "material.smts", "material.youngs_modulus", "material.poissons_ratio",
    "corrosion_allowance", "pressure.design_internal_pressure", "pressure.content_density",
    "pressure.seawater_density", "pressure.gravity", "locations.hang-off.depth",
    "locations.touchdown.depth", "scenarios.operating.load_multiplier",
    "scenarios.extreme.load_multiplier", "scenarios.survival.load_multiplier", "utilisation_limit",
])
def test_rejects_wrong_unit_for_every_consumed_input(edited_inputs, field):
    data, build = edited_inputs
    entry = data
    for key in field.split("."):
        entry = entry[key]
    entry["unit"] = "MPa"  # In particular, 60 with unit MPa cannot be read as 60 Pa.
    if field == "pressure.design_internal_pressure":
        entry["value"] = 60
    with pytest.raises(ValueError, match=field):
        build()


def test_content_head_uses_hang_off_datum(edited_inputs):
    data, build = edited_inputs
    data["locations"]["hang-off"]["depth"]["value"] = 100
    rows = build()["rows"]
    assert {r["internal_pressure_pa"] for r in rows if r["location"] == "hang-off"} == {20e6}
    touchdown = {r["internal_pressure_pa"] for r in rows if r["location"] == "touchdown"}
    assert touchdown == {27_502_087.25}
    assert {r["external_pressure_pa"] for r in rows if r["location"] == "hang-off"} == {1_005_181.625}


def test_configured_limit_controls_status_report_and_chart(builder, edited_inputs):
    data, build = edited_inputs
    data["utilisation_limit"]["value"] = 0.4
    results = build()
    for row in results["rows"]:
        assert row["status"] == ("pass" if row["max_utilisation"] <= 0.4 else "violation")
    count = sum(r["max_utilisation"] > 0.4 for r in results["rows"])
    report = builder.render_report(results)
    assert f"{count} of 72 rows exceed the limit 0.4" in report
    assert "limit 1.0" not in report.split("## Design factors")[0]
    assert "Utilisation limit 0.4" in builder.render_svg(results["sensitivity"], limit=0.4)


def test_mixed_outcome_summary_counts_exceedances(builder, edited_inputs):
    data, build = edited_inputs
    data["scenarios"]["survival"]["load_multiplier"]["value"] = 4
    results = build()
    assert sum(r["status"] == "violation" for r in results["rows"]) == 12
    assert "12 of 72 rows exceed the limit 1.0" in builder.render_report(results)


def test_base_wall_lookup_is_independent_of_static_order(builder, tmp_path, monkeypatch):
    static = json.loads(STATIC.read_text(encoding="utf-8"))
    case = next(c for c in static["cases"] if c["case_id"] == "scr-1000m-8in")
    case["sensitivity"] = case["sensitivity"][1:] + case["sensitivity"][:1]
    copied = tmp_path / "static.json"
    copied.write_text(json.dumps(static), encoding="utf-8")
    data = yaml.safe_load(INPUT.read_text(encoding="utf-8"))
    data["static_results"] = str(copied)
    edited = tmp_path / "code-check.yml"
    edited.write_text(yaml.safe_dump(data), encoding="utf-8")
    monkeypatch.setattr(builder, "INPUT", edited)
    results = builder.build_results()
    base = next(s for s in results["sensitivity"] if s["wall_step"] == "base")
    for step in results["sensitivity"]:
        assert step["change_percent"] == pytest.approx(
            100 * (step["governing_utilisation"] / base["governing_utilisation"] - 1), abs=1e-12)


def test_unbounded_base_has_no_percentage_comparison(builder, edited_inputs):
    data, build = edited_inputs
    data["pressure"]["design_internal_pressure"]["value"] = 100e6
    results = build()
    assert all(s["change_percent"] is None for s in results["sensitivity"])
    report = builder.render_report(results)
    svg = builder.render_svg(results["sensitivity"])
    assert "n/a" in report and "n/a" in svg
    assert "nan" not in report.lower() and "nan" not in svg.lower()


def test_retained_json_preserves_utilisation_agreement(builder, results):
    saved = json.loads(builder.dump_json(results))
    for retained, original in zip(saved["rows"], results["rows"]):
        for check in ("burst", "collapse", "combined"):
            key = f"{check}_utilisation"
            assert retained[key] == pytest.approx(original[key], rel=1e-9, abs=1e-15)
