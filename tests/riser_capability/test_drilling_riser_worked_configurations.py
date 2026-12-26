"""Value checks for the drilling riser worked configurations (issue 3944).

Expected values are recomputed here with math from the YAML inputs and the cited
21 in joint files; no builder comparator is reused for the closed-form limits.
"""

import importlib.util
import math
from pathlib import Path
import re
import xml.etree.ElementTree as ET

import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/riser_capability/build_drilling_riser_worked_configurations.py"
INPUT = ROOT / "examples/workflows/riser-worked-configurations/drilling-762m.yml"
REPORT = ROOT / "docs/domains/risers/worked-configurations/drilling-riser-worked-configurations.md"


@pytest.fixture(scope="module")
def builder():
    assert SCRIPT.is_file(), "drilling worked-configuration builder is missing"
    spec = importlib.util.spec_from_file_location("drilling_builder", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


@pytest.fixture(scope="module")
def results(builder):
    return builder.build_results()


@pytest.fixture(scope="module")
def hand():
    """Hand calculation of section, tension budget and current load (math only)."""
    v = {k: i["value"] for k, i in yaml.safe_load(INPUT.read_text(encoding="utf-8"))["inputs"].items()}
    od, wall = 21 * 0.0254, 0.875 * 0.0254
    inner = od - 2 * wall
    area, bore = math.pi / 4 * (od**2 - inner**2), math.pi / 4 * inner**2
    g, length = v["gravity_m_s2"], v["length_m"]
    ws = area * (v["steel_density_kg_m3"] - v["seawater_density_kg_m3"]) * g * length
    head = bore * g * (v["mud_density_kg_m3"] * length - v["seawater_density_kg_m3"] * v["water_depth_m"])
    minimum = v["f_wt"] * ws + head

    def mean_tension(ratio):
        return ratio * minimum - 0.5 * (ws + head)

    return {"v": v, "L": length, "ws": ws, "head": head, "minimum": minimum, "mean_tension": mean_tension,
            "ei": v["youngs_modulus_pa"] * math.pi / 64 * (od**4 - inner**4),
            "w": 0.5 * v["seawater_density_kg_m3"] * v["drag_coefficient"] * od * v["current_speed_m_s"] ** 2}


def test_inputs_carry_unit_status_source_and_cite_section_files():
    doc = yaml.safe_load(INPUT.read_text(encoding="utf-8"))
    for name, item in doc["inputs"].items():
        assert set(item) == {"value", "unit", "status", "source"}, name
        assert item["status"] in {"cited", "assumed"} and item["source"], name
    assert doc["inputs"]["flexjoint_mean_limit_deg"]["status"] == "assumed"
    assert doc["inputs"]["flexjoint_max_limit_deg"]["status"] == "assumed"
    for path in doc["section_files"]:
        geometry = yaml.safe_load((ROOT / path).read_text(encoding="utf-8"))["Outer_Pipe"]["Geometry"]
        assert (geometry["Nominal_OD"], geometry["Design_WT"]) == (21, 0.875)


def test_tension_budget_against_hand_calculation(results, hand):
    tension, base = results["tension"], results["base"]
    assert tension["submerged_steel_weight_kn"] * 1000 == pytest.approx(hand["ws"], rel=1e-12)
    assert tension["minimum_slip_ring_tension_kn"] * 1000 == pytest.approx(hand["minimum"], rel=1e-12)
    top = hand["v"]["base_tension_ratio"] * hand["minimum"]
    assert base["top_tension_kn"] * 1000 == pytest.approx(top, rel=1e-12)
    assert base["top_tension_margin_kn"] > 0
    bottom = top - hand["ws"] - hand["head"]
    assert bottom > 0 and base["effective_tension_status"] == "pass"
    assert base["effective_tension_kn"][-1] * 1000 == pytest.approx(bottom, rel=1e-12)
    assert min(base["effective_tension_kn"]) == base["effective_tension_kn"][-1]


def test_pure_offset_gives_rigid_tilt_and_zero_moment(results, hand):
    limit = results["closed_form_limits"]["offset_only"]
    tilt = hand["v"]["offset_fractions"][-1] * hand["v"]["water_depth_m"] / hand["L"]
    assert limit["angle_lower_rad"] == pytest.approx(tilt, rel=1e-12)
    assert limit["angle_upper_rad"] == pytest.approx(tilt, rel=1e-12)
    assert limit["max_moment_nm"] == pytest.approx(0.0, abs=1e-6)


def test_pure_current_lower_angle_near_wl_over_2t(results, hand):
    tension, length, w = hand["mean_tension"](hand["v"]["base_tension_ratio"]), hand["L"], hand["w"]
    k = math.sqrt(tension / hand["ei"])
    exact = w / tension * (length / 2 - math.tanh(k * length / 2) / k)
    string = w * length / (2 * tension)
    limit = results["closed_form_limits"]["current_only"]
    assert limit["angle_lower_rad"] == pytest.approx(exact, rel=1e-9)
    assert limit["string_limit_rad"] == pytest.approx(string, rel=1e-12)
    # the beam correction is -w/(kT): small against wL/(2T) for kL >> 1
    assert string - exact == pytest.approx(w / (k * tension), rel=1e-9)
    assert (string - exact) / string < 2 / (k * length) + 1e-12


def test_combined_response_and_flexjoint_criteria(results, hand):
    tension, length, w, ei = hand["mean_tension"](hand["v"]["base_tension_ratio"]), hand["L"], hand["w"], hand["ei"]
    k = math.sqrt(tension / ei)
    current = w / tension * (length / 2 - math.tanh(k * length / 2) / k)
    moment = ei * w / tension * (1 - 1 / math.cosh(k * length / 2))
    rows = results["base"]["static_response"]
    assert [r["offset_fraction"] for r in rows] == [0.01, 0.02, 0.04]
    for row in rows:
        tilt = row["offset_fraction"] * hand["v"]["water_depth_m"] / length
        assert row["angle_lower_deg"] == pytest.approx(math.degrees(tilt + current), rel=1e-9)
        assert row["angle_upper_deg"] == pytest.approx(math.degrees(tilt - current), rel=1e-9)
        assert row["max_moment_knm"] * 1000 == pytest.approx(moment, rel=1e-9)
        assert row["comparator"]["status"] == "pass"
        for kind in ("mean", "max"):
            check, limit = row[f"lower_angle_{kind}_limit"], hand["v"][f"flexjoint_{kind}_limit_deg"]
            assert check["margin_deg"] == pytest.approx(limit - row["angle_lower_deg"], rel=1e-12)
            assert check["status"] == ("pass" if row["angle_lower_deg"] <= limit else "violation")
    assert rows[-1]["lower_angle_mean_limit"]["status"] == "violation"  # 4 % offset exceeds 2.0 deg


def test_varying_tension_lower_angle_against_string_hand_calculation(results, hand):
    """#4860: the 762 m case with tension falling from top to bottom (Table 4a).

    Hand comparator: taut string, T(z) = Tb + q z, T y' = C - w z,
    C = [X + w (L/q - Tb ln(Tt/Tb)/q^2)] q / ln(Tt/Tb), lower slope C/Tb, less
    the pinned-end bending layer term y''(0)/k0, y''(0) = -(q C + w Tb)/Tb^2,
    k0 = sqrt(Tb/EI).
    """
    ratio, length, w, ei = hand["v"]["base_tension_ratio"], hand["L"], hand["w"], hand["ei"]
    top = ratio * hand["minimum"]
    bottom = top - (hand["ws"] + hand["head"])
    q, log = (top - bottom) / length, math.log(top / bottom)
    rows = results["base"]["static_response"]
    for row in rows:
        x = row["offset_fraction"] * hand["v"]["water_depth_m"]
        c = (x + w * (length / q - bottom * log / q**2)) * q / log
        string = c / bottom
        layer = -(q * c + w * bottom) / bottom**2 / math.sqrt(bottom / ei)
        vt = row["varying_tension"]
        assert vt["top_tension_kn"] * 1000 == pytest.approx(top, rel=1e-9)
        assert vt["bottom_tension_kn"] * 1000 == pytest.approx(bottom, rel=1e-9)
        assert vt["string_angle_lower_deg"] == pytest.approx(math.degrees(string), rel=1e-9)
        # First-order hand estimate. The bending layer here is long against the
        # tension change (q/(Tb k0) = 0.064), so the estimate omits terms of
        # about 1.5 %; tests/drilling_riser/test_riser_response.py checks the
        # solver against solve_bvp to 1e-4.
        assert vt["angle_lower_deg"] == pytest.approx(math.degrees(string + layer), rel=0.02)
        assert math.degrees(string + layer) < vt["angle_lower_deg"] < vt["string_angle_lower_deg"]
        assert vt["angle_lower_deg"] > row["angle_lower_deg"]  # constant mid-length T understates it
    # the 2 % offset passes the 2.0 deg mean limit by 0.002 deg at constant
    # tension and fails it once the tension varies along the riser
    assert rows[1]["lower_angle_mean_limit"]["status"] == "pass"
    assert rows[1]["varying_tension"]["lower_angle_mean_limit"]["status"] == "violation"
    assert rows[1]["varying_tension"]["angle_lower_deg"] == pytest.approx(3.785, abs=0.001)


def test_period_methods_agree_for_string_dominated_modes(results, hand):
    v, length = hand["v"], hand["L"]
    top = v["base_tension_ratio"] * hand["minimum"]
    bottom = top - hand["ws"] - hand["head"]
    mass = results["section"]["mass_per_m_kg"]
    compared = 0
    for p in results["periods"]:
        n = p["mode"]
        # exact string travel time for linear tension: integral dz/sqrt(T/m) = 2L sqrt(m)/(sqrt(Tt)+sqrt(Tb))
        assert p["wkb_period_s"] == pytest.approx(4 * length * math.sqrt(mass) / (math.sqrt(top) + math.sqrt(bottom)) / n,
                                                  rel=1e-4)
        bending = hand["ei"] * (n * math.pi / length) ** 2 / bottom
        assert p["bending_parameter"] == pytest.approx(bending, rel=1e-12)
        assert p["relative_difference"] == pytest.approx(p["wkb_period_s"] / p["beam_period_s"] - 1, rel=1e-12)
        if bending <= v["string_dominated_limit"]:
            compared += 1
            assert abs(p["relative_difference"]) <= v["period_relative_tolerance"]
            assert p["status"] == "agree"
        else:
            assert p["status"].startswith("not compared")
    assert compared >= 4


def test_period_disagreement_is_reported_not_hidden(builder):
    difference, status = builder.period_status(10.0, 11.0, 0.01, 0.05, 0.1)
    assert difference == pytest.approx(0.1) and status.startswith("disagree")
    assert builder.period_status(10.0, 10.2, 0.2, 0.05, 0.1)[1].startswith("not compared")


def test_tension_sensitivity_change_of_lower_angle(results, hand):
    length, w, ei = hand["L"], hand["w"], hand["ei"]

    def lower(ratio, fraction):
        tension = hand["mean_tension"](ratio)
        k = math.sqrt(tension / ei)
        return math.degrees(fraction * hand["v"]["water_depth_m"] / length
                            + w / tension * (length / 2 - math.tanh(k * length / 2) / k))

    rows = results["sensitivity"]
    assert sorted({r["tension_ratio"] for r in rows}) == [1.1, 1.25, 1.5]
    for row in rows:
        base = lower(hand["v"]["base_tension_ratio"], row["offset_fraction"])
        assert row["angle_lower_deg"] == pytest.approx(lower(row["tension_ratio"], row["offset_fraction"]), rel=1e-9)
        assert row["change_percent"] == pytest.approx(100 * (row["angle_lower_deg"] / base - 1), rel=1e-6)
        assert (row["change_percent"] > 0) == (row["tension_ratio"] < hand["v"]["base_tension_ratio"])


def test_report_scope_statements_and_schematic():
    text = REPORT.read_text(encoding="utf-8")
    assert "Dynamic response, riser recoil, hang-off and VIV are not established" in text
    assert "docs/domains/orcaflex/library/campaigns/generic-drilling-riser/" in text
    assert "## Reproduce appendix" in text and "## Run-it-yourself prompt" in text
    assert "0.875 in (22.225 mm)" in text
    lowered = text.lower()
    for word in ("acceptable", "conservative", "safe ", " we ", "approved", "cleared"):
        assert word not in lowered, word
    svg = ET.fromstring(re.search(r"<svg.*?</svg>", text, re.S).group(0))
    assert 'currentColor' in ET.tostring(svg, encoding="unicode")
    assert not any(e.tag.endswith("rect") for e in svg.iter())
    assert len([e for e in svg.iter() if e.tag.endswith("polyline")]) == 3
    assert "Lateral scale 5 times the vertical scale" in text


def test_check_mode_reproduces_and_detects_drift(builder, tmp_path):
    outputs = builder.build_outputs()
    assert builder.write_or_check(outputs, check=True) == 0
    assert builder.write_or_check(outputs, root=tmp_path) == 0
    assert builder.write_or_check(outputs, root=tmp_path, check=True) == 0
    target = tmp_path / next(iter(outputs))
    target.write_text(target.read_text(encoding="utf-8").replace("0", "1", 1), encoding="utf-8")
    assert builder.write_or_check(outputs, root=tmp_path, check=True) == 1


def test_half_point_rounding_ignores_floating_point_noise(builder):
    """The current load is 82.01025, on a 6-digit half-point; one ulp either side
    must not change the committed digit (issue #5482)."""
    import math

    value = 82.01025
    expected = float(format(value, ".6g"))
    assert expected == 82.0102
    for noisy in (math.nextafter(value, 0.0), value, math.nextafter(value, math.inf)):
        assert builder.round_values(noisy) == expected


@pytest.fixture(scope="module")
def depth_outputs(builder):
    return builder.build_outputs()


@pytest.mark.parametrize("depth,feet", [(762, 2500), (1524, 5000), (3048, 10000)])
def test_depth_outputs(builder, depth_outputs, depth, feet):
    import json
    from xml.etree import ElementTree

    outputs = depth_outputs
    stem = "drilling-riser" + ("" if depth == 762 else f"-{depth}m")
    data = json.loads(outputs[builder.OUTPUT / f"{stem}-results.json"])
    assert data["inputs"]["length_m"]["value"] == pytest.approx(feet * 0.3048)
    # Uniform drag per metre = 0.5 x 1025 x 1.2 x (21 x 0.0254) x 0.5^2.
    assert data["current_load_n_per_m"] == pytest.approx(82.01025)
    assert len(data["periods"]) == 5
    assert all(f"_{feet}ft_" in name for name in data["section_files"])
    svg = outputs[builder.OUTPUT / "figures" / f"drilling-{depth}m.svg"]
    assert f"{depth} m" in "".join(ElementTree.fromstring(svg).itertext())


def test_flexjoint_sources_match_api_rp_16q_crosswalk_revision():
    """#6724: report and input sources state the crosswalk revision, not a placeholder."""
    import csv

    rows = csv.DictReader((ROOT / "data/riser_database/standards_crosswalk.csv").open(encoding="utf-8"))
    revision = next(r["registry_revision"] for r in rows if r["code_id"] == "api-rp-16q")
    folder = ROOT / "examples/workflows/riser-worked-configurations"
    reports = ROOT / "docs/domains/risers/worked-configurations"
    texts = [SCRIPT.read_text(encoding="utf-8")]
    for depth in ("762m", "1524m", "3048m"):
        doc = yaml.safe_load((folder / f"drilling-{depth}.yml").read_text(encoding="utf-8"))
        for key in ("flexjoint_mean_limit_deg", "flexjoint_max_limit_deg"):
            source = doc["inputs"][key]["source"]
            assert f"crosswalk revision is {revision}" in source, (depth, key)
        stem = "drilling-riser" if depth == "762m" else f"drilling-riser-{depth}"
        texts += [(reports / f"{stem}-worked-configurations.md").read_text(encoding="utf-8"),
                  (reports / f"{stem}-results.json").read_text(encoding="utf-8")]
    for text in texts:
        assert "public-metadata-required-before-citation-use" not in text
        assert "not established from a held edition" not in text
