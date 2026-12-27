"""API STD 2RD load-case screen of all worked SCR and SLWR cases against math-only hand checks."""

import importlib.util
import json
import math
from pathlib import Path
import re
import subprocess
import sys
import xml.etree.ElementTree as ET

import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/riser_capability/build_riser_code_check_worked_configurations.py"
INPUT = ROOT / "examples/workflows/riser-worked-configurations/code-check-scr-slwr.yml"
OUTPUT = ROOT / "docs/domains/risers/worked-configurations"
STATIC = OUTPUT / "scr-slwr-results.json"
IDS = ("scr-1000m-8in", "scr-1500m-10in", "scr-2000m-12in",
       "slwr-1500m-8in", "slwr-2000m-10in", "slwr-2500m-12in")
MULTIPLIERS = {"operating": 1.0, "extreme": 1.2, "survival": 1.5}
SVG = "{http://www.w3.org/2000/svg}"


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


def hand_check(inside, outside, tension, moment, step, od):
    """Thin-wall burst, transition collapse and linear interaction, math only."""
    t = step["wall_thickness_m"]
    smys, smts, e, nu = 448e6, 531e6, 207e9, 0.3
    inner = od - 2*t
    p_b = 0.45 * (smys + smts) * math.log(od / inner)
    p_net = inside - outside
    p_el = 2 * e * (t/od)**3 / (1 - nu**2)
    p_y = 2 * smys * t / od
    p_c = p_el * p_y / math.sqrt(p_el**2 + p_y**2)
    t_y = smys * math.pi / 4 * (od**2 - inner**2)
    m_y = math.pi / 4 * smys * (od - t)**2 * t
    capacity = p_c if outside > inside else p_b
    f_corr = math.sqrt(0.80**2 - (p_net / capacity)**2)
    return {"burst": p_net / (0.80 * p_b), "collapse": outside / (0.60 * p_c),
            "combined": (abs(tension) / t_y + abs(moment) / m_y) / f_corr}, f_corr


def test_pressures_by_hand_arithmetic(results):
    rows = results["cases"][0]["rows"]
    touchdown = {(r["internal_pressure_pa"], r["external_pressure_pa"]) for r in rows if r["location"] == "touchdown"}
    hang_off = {(r["internal_pressure_pa"], r["external_pressure_pa"]) for r in rows if r["location"] == "hang-off"}
    assert hang_off == {(20e6, 0.0)}
    (inside, outside), = touchdown
    assert inside == pytest.approx(28_335_652.5, rel=1e-12)  # 20e6 + 850*9.80665*1000
    assert outside == pytest.approx(10_051_816.25, rel=1e-12)  # 1025*9.80665*1000
    # Sag moves with offset even at fixed depth and weight.
    sag = {r["offset"]: r["depth_m"] for r in results["cases"][3]["rows"] if r["location"] == "sag bend"}
    assert sag == pytest.approx({"near": 1366.165, "zero": 1350, "far": 1332.574, "cross": 1349.836}, abs=1e-9)
    for case in (results["cases"][2], results["cases"][5]):
        assert {r["internal_pressure_pa"] for r in case["rows"]} == {20e6}  # zero content density
    assert max(r["external_pressure_pa"] for r in results["cases"][5]["rows"]) == pytest.approx(25_129_540.625)


def test_all_walls_offsets_scenarios_and_sections(results):
    assert [case["case_id"] for case in results["cases"]] == list(IDS)
    for case in results["cases"]:
        locations = {"hang-off", "touchdown"}
        if case["case_id"].startswith("slwr"):
            locations.add("sag bend")
        keys = {(r["wall_step"], r["offset"], r["scenario"], r["location"]) for r in case["rows"]}
        assert len(case["rows"]) == len(keys) == 36 * len(locations)
        assert keys == {(wall, offset, scenario, location) for wall in ("thinner", "base", "thicker")
                        for offset in ("near", "zero", "far", "cross")
                        for scenario in MULTIPLIERS for location in locations}
    assert sum(len(c["rows"]) for c in results["cases"]) == 540
    criterion = results["criterion"]
    assert set(criterion["checks"]) == {"burst", "collapse", "combined"}
    assert criterion["basis"] == "API-STD-2RD" and criterion["limit"]["value"] == 1.0
    assert criterion["relation"] == "<="


@pytest.mark.parametrize("case_id", IDS)
def test_engine_matches_math_only_hand_check(results, case_id):
    static = next(c for c in json.loads(STATIC.read_text(encoding="utf-8"))["cases"] if c["case_id"] == case_id)
    case = next(c for c in results["cases"] if c["case_id"] == case_id)
    od = static["inputs"]["pipe"]["outer_diameter_m"]
    water_depth = static["inputs"]["water_depth_m"]
    density = static["inputs"]["weight_basis"]["content_density_kg_m3"]
    offsets = dict(zip(("near", "zero", "far", "cross"), static["offset_results"], strict=True))
    for row in case["rows"]:
        step = next(s for s in static["sensitivity"] if s["wall_step"] == row["wall_step"])
        offset = offsets[row["offset"]]
        assert row["offset_m"] == offset["offset_m"]
        source = next(s for s in step["stress_comparisons"] if s["offset_m"] == offset["offset_m"])
        w, h, top = step["submerged_weight_n_m"], source["horizontal_tension_n"], source["top_tension_n"]
        if row["location"] == "hang-off":
            depth, tension, kappa = 0.0, top, w*h/top**2
        else:
            depth, tension, kappa = water_depth, h, w/h
            if row["location"] == "sag bend":
                # The first bare segment ends at buoyancy start. The depth to
                # its lowest point also follows from Ttop - H = w * depth.
                depth -= min(z for s, x, z in offset["shape"] if s < offset["buoyed_start_m"])
                assert depth == pytest.approx((top - h) / w, rel=1e-5)  # six-digit static forces
            if row["wall_step"] == "base":
                field = "sag_curvature_per_m" if row["location"] == "sag bend" else "touchdown_curvature_per_m"
                assert offset[field] == pytest.approx(kappa, rel=1e-5)
                kappa = offset[field]
        inside, outside = 20e6 + density * 9.80665 * depth, 1025 * 9.80665 * depth
        inner = od - 2*step["wall_thickness_m"]
        moment = 207e9 * math.pi / 64 * (od**4 - inner**4) * kappa
        factor = MULTIPLIERS[row["scenario"]]
        assert row["load_multiplier"] == factor
        assert row["depth_m"] == pytest.approx(depth, rel=1e-12)
        assert row["internal_pressure_pa"] == pytest.approx(inside, rel=1e-12)
        assert row["external_pressure_pa"] == pytest.approx(outside, rel=1e-12)
        assert row["static_tension_n"] == tension
        assert row["curvature_per_m"] == pytest.approx(kappa, rel=1e-12)
        assert row["effective_tension_n"] == pytest.approx(factor * tension, rel=1e-12)
        assert row["bending_moment_nm"] == pytest.approx(factor * moment, rel=1e-12)
        expected, corrected = hand_check(inside, outside, factor * tension, factor * moment, step, od)
        assert row["combined_corrected_design_factor"] == pytest.approx(corrected, rel=1e-12)
        for check, value in expected.items():
            assert row[f"{check}_utilisation"] == pytest.approx(value, rel=1e-12)
        assert row["governing_check"] == max(expected, key=expected.get)
        assert row["max_utilisation"] == pytest.approx(max(expected.values()), rel=1e-12)
        assert row["status"] == ("pass" if max(expected.values()) <= 1.0 else "violation")
        assert row["comparator_max_difference"] <= 1e-9
    assert results["comparator"]["status"] == "pass"


def test_cited_factor_lines_hold_the_factor(builder, results):
    for factor, reference in zip(results["factors"], builder.FACTORS, strict=True):
        line = (ROOT / factor["file"]).read_text(encoding="utf-8").splitlines()[factor["line"] - 1]
        assert reference[5] in line
    applied = {(f[0], f[1]) for f in builder.FACTORS if f[1] is not None}
    assert {("burst design factor f_d", 0.8), ("collapse design factor f_c", 0.6),
            ("combined base design factor F_d", 0.8)} <= applied


def test_wall_sensitivity_percentages(results):
    for case in results["cases"]:
        rows, steps = case["rows"], case["sensitivity"]
        assert [s["wall_step"] for s in steps] == ["thinner", "base", "thicker"]
        assert steps[0]["wall_thickness_m"] < steps[1]["wall_thickness_m"] < steps[2]["wall_thickness_m"]
        base = steps[1]["governing_utilisation"]
        for step in steps:
            governing = max((r for r in rows if r["wall_step"] == step["wall_step"]), key=lambda r: r["max_utilisation"])
            assert step["governing_utilisation"] == governing["max_utilisation"]
            assert step["governing_case"] == governing["name"]
            assert step["governing_check"] == governing["governing_check"]
            assert step["change_percent"] == pytest.approx(100 * (governing["max_utilisation"] - base) / base, abs=1e-12)
    steps = results["cases"][-1]["sensitivity"]
    assert [s["governing_check"] for s in steps] == ["collapse", "collapse", "combined"]
    assert [s["change_percent"] for s in steps] == pytest.approx([23.711608, 0.0, -6.869971], abs=1e-6)


def test_inputs_carry_unit_status_and_source():
    data = yaml.safe_load(INPUT.read_text(encoding="utf-8"))
    entries = [*[v for k, v in data["material"].items() if k != "grade"], data["corrosion_allowance"],
               *data["pressure"].values(), *[v["depth"] for v in data["locations"].values()],
               *[v["load_multiplier"] for v in data["scenarios"].values()], data["utilisation_limit"],
               data["comparison_tolerance"]]
    assert len(entries) == 14
    for entry in entries + list(data["static_fields"].values()):
        assert entry["unit"] and entry["source"] and entry["status"] in {"cited", "assumed"}


def test_report_and_chart(results):
    report = (OUTPUT / "code-check-scr-slwr.md").read_text(encoding="utf-8")
    for text in ("DNV-ST-F201 is not implemented in this engine", "https://github.com/vamseeachanta/digitalmodel/issues/878",
                 "api_std_2rd.py:112", "api_std_2rd.py:158", "api_std_2rd.py:47", "Worked TTR results are absent",
                 "## Reproduce", "## Run-it-yourself prompt", "18.263", "0 of 540 rows exceed the limit 1.0"):
        assert text in report
    lines = report.splitlines()
    for i, line in enumerate(lines[:-1]):
        if line.startswith("|") and not lines[i + 1].startswith("|"):
            assert lines[i + 2].startswith("Table "), f"caption missing below table ending at line {i + 1}"
    elevations = re.findall(r"<svg .*?</svg>", report, re.DOTALL)
    for case_id, markup in zip(IDS, elevations, strict=True):
        assert case_id in markup and "currentColor" in markup and "<rect" not in markup
        markers = ET.fromstring(markup).findall(f".//{SVG}circle")
        assert len(markers) == (3 if case_id.startswith("slwr") else 2)
    svg = (OUTPUT / "figures/code-check-scr-slwr-wall-sensitivity.svg").read_text(encoding="utf-8")
    root = ET.fromstring(svg)
    assert "currentColor" in svg and "#" not in svg
    bars = root.findall(f".//{SVG}rect")
    changes = [step["change_percent"] for case in results["cases"] for step in case["sensitivity"]
               if step["wall_step"] != "base"]
    assert len(bars) == 12
    zero = float(root.find(f".//{SVG}path").get("d").split()[0][1:])
    scale = 400 / (max(changes) - min(changes))
    for bar, change in zip(bars, changes, strict=True):
        assert f"{change:+.1f}%" in svg
        assert float(bar.get("width")) == pytest.approx(abs(change) * scale, abs=0.006)
        assert float(bar.get("x")) == pytest.approx(zero + min(change, 0) * scale, abs=0.011)


def test_net_pressure_above_combined_domain_reports_violation(builder, edited_inputs):
    # 60 MPa at hang-off: thinner wall p_b = 0.45*(448+531) MPa*ln(219.075/187.325) = 68.98 MPa,
    # p_net/p_b = 0.870 > F_d = 0.80, so burst = 60/(0.8*68.98) = 1.087 and combined is unbounded.
    data, build = edited_inputs
    data["pressure"]["design_internal_pressure"]["value"] = 60e6
    results = build()
    first = results["cases"][0]
    row = next(r for r in first["rows"] if r["wall_step"] == "thinner" and r["location"] == "hang-off")
    assert row["burst_utilisation"] == pytest.approx(60e6 / (0.8 * 0.45 * 979e6 * math.log(0.219075 / 0.187325)),
                                                     rel=1e-12)
    assert row["combined_utilisation"] == math.inf and row["status"] == "violation"
    assert first["sensitivity"][0]["governing_utilisation"] == math.inf
    assert results["comparator"]["status"] == "pass"
    assert '"combined_utilisation": "Infinity"' in builder.dump_json(results)
    count = sum(r["status"] == "violation" for c in results["cases"] for r in c["rows"])
    assert f"{count} of 540 rows exceed the limit 1.0" in builder.render_report(results)
    assert len(ET.fromstring(builder.render_svg(results["cases"], 1.0)).findall(f".//{SVG}rect")) == 12


def test_check_mode_passes_and_detects_drift(builder, tmp_path):
    completed = subprocess.run([sys.executable, "-B", str(SCRIPT), "--check"], cwd=ROOT,
                               capture_output=True, text=True, check=False)
    assert completed.returncode == 0, completed.stdout + completed.stderr
    outputs = builder.build_outputs()
    assert builder.write_or_check(outputs, root=tmp_path) == 0
    for relative, content in outputs.items():
        path = tmp_path / relative
        path.write_text(content + " ", encoding="utf-8")
        assert builder.write_or_check(outputs, root=tmp_path, check=True) == 1
        assert path.read_text(encoding="utf-8") == content + " "
        path.write_text(content, encoding="utf-8")
    assert builder.write_or_check(outputs, root=tmp_path, check=True) == 0


@pytest.fixture
def edited_inputs(builder, tmp_path):
    data = yaml.safe_load(INPUT.read_text(encoding="utf-8"))
    edited = tmp_path / "code-check.yml"

    def build():
        edited.write_text(yaml.safe_dump(data), encoding="utf-8")
        return builder.build_results(edited)

    return data, build


@pytest.mark.parametrize("field", [
    "material.smys", "material.smts", "material.youngs_modulus", "material.poissons_ratio",
    "corrosion_allowance", "pressure.design_internal_pressure", "static_fields.content_density",
    "pressure.seawater_density", "pressure.gravity", "locations.hang-off.depth",
    "static_fields.water_depth", "static_fields.curvature", "static_fields.weight", "static_fields.tension",
    "static_fields.outer_diameter", "static_fields.wall", "static_fields.offset", "static_fields.elevation",
    "comparison_tolerance", "scenarios.operating.load_multiplier",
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
    rows = build()["cases"][0]["rows"]
    assert {r["internal_pressure_pa"] for r in rows if r["location"] == "hang-off"} == {20e6}
    touchdown = {r["internal_pressure_pa"] for r in rows if r["location"] == "touchdown"}
    assert touchdown == {27_502_087.25}
    assert {r["external_pressure_pa"] for r in rows if r["location"] == "hang-off"} == {1_005_181.625}


def test_configured_limit_controls_status_report_and_chart(builder, edited_inputs):
    data, build = edited_inputs
    data["utilisation_limit"]["value"] = 0.4
    results = build()
    rows = [r for case in results["cases"] for r in case["rows"]]
    for row in rows:
        assert row["status"] == ("pass" if row["max_utilisation"] <= 0.4 else "violation")
    count = sum(r["max_utilisation"] > 0.4 for r in rows)
    report = builder.render_report(results)
    assert f"{count} of 540 rows exceed the limit 0.4" in report
    assert "limit 1.0" not in report.split("## Inputs and factors")[0]
    assert "Utilisation limit 0.4" in builder.render_svg(results["cases"], limit=0.4)


def test_mixed_outcome_summary_counts_exceedances(builder, edited_inputs):
    data, build = edited_inputs
    data["scenarios"]["survival"]["load_multiplier"]["value"] = 4
    results = build()
    assert sum(r["status"] == "violation" for r in results["cases"][0]["rows"]) == 12
    count = sum(r["status"] == "violation" for c in results["cases"] for r in c["rows"])
    assert f"{count} of 540 rows exceed the limit 1.0" in builder.render_report(results)


def test_wall_and_offset_lookup_is_independent_of_static_order(results, tmp_path, edited_inputs):
    static = json.loads(STATIC.read_text(encoding="utf-8"))
    for case in static["cases"]:
        case["sensitivity"] = case["sensitivity"][1:] + case["sensitivity"][:1]
        for step in case["sensitivity"]:
            step["stress_comparisons"].reverse()
    copied = tmp_path / "static.json"
    copied.write_text(json.dumps(static), encoding="utf-8")
    data, build = edited_inputs
    data["static_results"] = str(copied)
    assert build()["cases"] == results["cases"]


def test_sag_depth_requires_matching_wall_geometry(builder):
    case = next(c for c in json.loads(STATIC.read_text(encoding="utf-8"))["cases"] if c["case_id"] == "slwr-1500m-8in")
    step = case["sensitivity"][0]
    step["configuration"]["sag_fraction"] = 0.2
    with pytest.raises(ValueError, match="sag depth not established"):
        list(builder.sections(case, step, case["offset_results"][0], 0.0))


def test_unbounded_base_has_no_percentage_comparison(builder, edited_inputs):
    data, build = edited_inputs
    data["pressure"]["design_internal_pressure"]["value"] = 100e6
    results = build()
    assert all(s["change_percent"] is None for case in results["cases"] for s in case["sensitivity"])
    report = builder.render_report(results)
    svg = builder.render_svg(results["cases"], 1.0)
    assert "n/a" in report and "n/a" in svg
    assert "nan" not in report.lower() and "nan" not in svg.lower()


def test_retained_json_preserves_utilisation_agreement(builder, results):
    saved = json.loads(builder.dump_json(results))
    for retained, original in zip(saved["cases"], results["cases"], strict=True):
        assert retained["rows"] == original["rows"]
        assert retained["sensitivity"] == original["sensitivity"]


@pytest.mark.parametrize("requirement", ["pressure", "standard", "factor_sources", "revision"])
def test_report_states_pressure_scope_and_standard_basis(builder, results, requirement):
    report = builder.render_report(results)
    if requirement == "pressure":
        section = report.split("## Loads and pressure by location\n", 1)[1].split("### ", 1)[0]
        assert "Combined loading is checked only at the design internal pressure" in section
        assert "including for the empty-pipe proxy" in section
        assert "Depressurised combined loading is not screened" in section
    elif requirement == "standard":
        assert 'API STD 2RD, "Dynamic Risers for Floating Production Systems"' in report.splitlines()[0]
        assert "is not established because the strategy lacks edition-specific citations" in report
    elif requirement == "factor_sources":
        section = report.split("| Factor or formula |", 1)[1].split("Table 5.", 1)[0]
        assert "| Value |" not in section
        for factor in results["factors"][:3]:
            row = next(line for line in section.splitlines() if factor["name"] in line)
            assert f"{factor['file'].split('/')[-1]}:{factor['line']}" in row
            value = next(f[1] for f in builder.FACTORS if f[0] == factor["name"])
            assert str(value) not in row
        assert "utilisation p_net / (f_d p_b)" in report
        assert "utilisation p_e / (f_c p_c)" in report
    else:
        assert report.index("## Revision history") < report.index("## Wall sensitivity")
        assert "Pressure scope, standard title and factor source references" in report


@pytest.mark.parametrize("source", ["generated", "retained"])
def test_json_design_factors_keep_references_without_values(builder, results, source):
    data = json.loads(builder.dump_json(results)) if source == "generated" else json.loads(
        (OUTPUT / "code-check-scr-slwr-results.json").read_text(encoding="utf-8"))
    for factor, reference in zip(data["factors"][:3], builder.FACTORS[:3], strict=True):
        name, _, unit, file, line, _ = reference
        assert factor == {"name": name, "unit": unit, "file": file, "line": line, "status": "cited"}
    for factor in data["factors"][3:]:
        assert "value" in factor and "text" in factor
