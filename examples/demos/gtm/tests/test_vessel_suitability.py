"""Regression and cache checks for the GTM vessel comparison."""

import json
import subprocess
import sys
from pathlib import Path

import pytest

from examples.demos.gtm import vessel_suitability as model

GTM = Path(__file__).resolve().parents[1]


def load(path):
    return json.loads(path.read_text(encoding="utf-8"))


@pytest.mark.parametrize("filename", ["csv_hlv_vessels.json", "pipelay_vessels.json"])
def test_catalog_requires_standards_assumptions_and_each_class_analogue(filename):
    catalog = load(GTM / "data" / filename)
    model.validate_catalog(catalog)
    for key in ("standard", *(v["id"] for v in catalog["vessels"])):
        ref = catalog["_sources"][key]
        assert ref["title"] and ref["url"].startswith("https://")
        del catalog["_sources"][key]
        with pytest.raises(ValueError, match=key):
            model.validate_catalog(catalog)
        catalog["_sources"][key] = ref
    catalog["_assumptions"] = [" "]
    with pytest.raises(ValueError, match="assumptions"):
        model.validate_catalog(catalog)


def test_mudmat_regression():
    scenario = load(GTM / "inputs/vessel_suitability.json")[0]
    catalog = load(GTM / "data/csv_hlv_vessels.json")
    large, medium = model.rank_vessels(scenario, catalog)
    # At 37.5 m the SWL is halfway between 3500 and 2800 t. Hs and
    # heave both consume 80% of their respective limits.
    assert large["checks"]["Crane SWL (t)"]["max"] == 3150
    assert large["suitability_score"] == 43.0
    assert large["go_nogo"] == "GO"
    assert large["limiting_drivers"] == ["Wave height Hs (m)", "Heave (m)"]
    assert medium["go_nogo"] == "NO_GO"
    assert medium["suitability_score"] == 0
    assert medium["limiting_drivers"] == ["Heave (m)", "Roll (deg)"]


def test_pipelay_regression():
    scenario = load(GTM / "inputs/vessel_suitability.json")[1]
    catalog = load(GTM / "data/pipelay_vessels.json")
    barge, plv = model.rank_vessels(scenario, catalog)
    assert (barge["rank"], barge["vessel_id"], barge["go_nogo"]) == (1, "PLV-002", "GO")
    assert barge["suitability_score"] == 40.2
    assert barge["limiting_drivers"] == ["Stinger length (m)", "Lay rate (km/day)"]
    assert barge["checks"]["Cost (units/km)"]["value"] == 0.5
    assert plv["go_nogo"] == "NO_GO"
    assert plv["limiting_drivers"] == ["Water depth (m)"]
    # At 20 m both qualify. The faster PLV has more reserve but costs more.
    scenario["water_depth_m"] = 20
    faster, cheaper = model.rank_vessels(scenario, catalog)
    assert faster["vessel_id"] == "PLV-001"
    assert faster["checks"]["Cost (units/km)"]["value"] == 0.625
    assert faster["suitability_score"] > cheaper["suitability_score"] > 0


@pytest.mark.parametrize(
    "field, value",
    [
        ("operation", "unknown"),
        ("hook_load_te", -1),
        ("radius_m", True),
        ("hs_m", float("nan")),
        ("wind_ms", float("inf")),
        ("min_dp_class", 4),
        ("min_dp_class", 1.5),
        ("depth_m", 500),
        ("max_heave_m", 0),
    ],
)
def test_bad_inputs_cannot_silently_qualify(field, value):
    scenario = load(GTM / "inputs/vessel_suitability.json")[0]
    scenario[field] = value
    with pytest.raises(ValueError, match=field):
        model.rank_vessels(scenario, load(GTM / "data/csv_hlv_vessels.json"))


def run_demo(output_dir, *args):
    return subprocess.run(
        [
            sys.executable,
            str(GTM / "demo_vessel_suitability.py"),
            "--output-dir",
            str(output_dir),
            *args,
        ],
        text=True,
        capture_output=True,
        timeout=60,
    )


def test_user_scenario_then_rerender_from_cache_alone(tmp_path):
    scenario = load(GTM / "inputs/vessel_suitability.json")[0]
    scenario.update(operation="jumper", hs_m=1, radius_m=45)
    path = tmp_path / "jumper.json"
    path.write_text(json.dumps([scenario]), encoding="utf-8")
    result = run_demo(tmp_path, "--input", str(path))
    assert result.returncode == 0, result.stderr
    matrix = tmp_path / "vessel_comparison_matrix.json"
    cache = load(matrix)
    (case,) = cache["suitability"]["scenarios"]
    assert case["requirements"] == scenario
    large, medium = case["ranking"]
    assert medium["limiting_drivers"] == ["Crane radius (m)"]
    assert "Crane SWL (t)" not in medium["checks"]
    report = tmp_path / "vessel_suitability_report.html"
    html = report.read_text(encoding="utf-8")
    assert all(
        label in html
        for label in (
            "Jumper",
            "Large CSV",
            "NO_GO",
            "Crane radius (m)",
            "DNV-ST-N001",
            "Assumptions",
            str(large["suitability_score"]),
        )
    )
    assert "PLV-001" not in html

    # Both a saved result and its source notes must survive without the input.
    path.unlink()
    report.unlink()
    large["suitability_score"] = 76.5
    cache["suitability"]["catalogs"]["csv_hlv_vessels.json"]["assumptions"] = ["Cached only"]
    matrix.write_text(json.dumps(cache), encoding="utf-8")
    before = matrix.read_bytes()
    result = run_demo(tmp_path, "--from-cache")
    assert result.returncode == 0, result.stderr
    rendered = report.read_text(encoding="utf-8")
    assert "Cached only" in rendered and "76.5" in rendered
    assert matrix.read_bytes() == before


def test_baseline_refresh_reproduces_tracked_rankings_and_keeps_legacy_keys(tmp_path):
    matrix = tmp_path / "vessel_comparison_matrix.json"
    expected = load(GTM / "results" / matrix.name)
    baseline = expected.pop("suitability")
    matrix.write_text(json.dumps(expected), encoding="utf-8")
    result = run_demo(tmp_path, "--from-cache")
    assert result.returncode != 0 and "Missing suitability cache" in result.stderr
    result = run_demo(tmp_path, "--force")
    assert result.returncode == 0, result.stderr
    assert load(matrix) == {**expected, "suitability": baseline}
    html = (tmp_path / "vessel_suitability_report.html").read_text(encoding="utf-8")
    assert "Mudmat" in html and "Pipelay" in html and "DNV-ST-F101" in html
    assert "Shallow Water Barge leads" in html


@pytest.mark.parametrize("operation", model.LIFT_OPERATIONS)
def test_lift_envelope_is_inclusive_and_does_not_average_away_a_failure(operation):
    scenario = load(GTM / "inputs/vessel_suitability.json")[0]
    scenario.update(operation=operation, radius_m=50, hook_load_te=2000)
    catalog = load(GTM / "data/csv_hlv_vessels.json")
    large, medium = model.rank_vessels(scenario, catalog)
    assert large["go_nogo"] == "GO"
    assert large["limiting_drivers"] == ["Crane radius (m)", "Crane SWL (t)"]
    assert "Crane radius (m)" in medium["limiting_drivers"]
    scenario.update(
        hook_load_te=2001,
        hook_height_m=61,
        min_wire_mbl_te=6600,
        window_h=11,
        tp_s=16,
        wind_ms=16,
        current_ms=2,
        water_depth_m=3001,
    )
    failed = model.rank_vessels(scenario, catalog)[0]
    assert failed["go_nogo"] == "NO_GO"
    assert set(failed["limiting_drivers"]) == {
        "Crane SWL (t)",
        "Hook height (m)",
        "Wire MBL (t)",
        "Wind (m/s)",
        "Current (m/s)",
        "Weather window (h)",
        "Peak period Tp (s)",
        "Water depth (m)",
    }


def test_dp_gate_can_exclude_an_otherwise_eligible_vessel():
    scenario = load(GTM / "inputs/vessel_suitability.json")[0]
    scenario.update(hs_m=1, min_dp_class=3)
    rows = model.rank_vessels(scenario, load(GTM / "data/csv_hlv_vessels.json"))
    assert rows[1]["go_nogo"] == "NO_GO"
    assert rows[1]["limiting_drivers"] == ["DP class"]


@pytest.mark.parametrize("method", ["J-lay", "reel-lay"])
def test_no_compatible_lay_method_and_stable_tie_break(method):
    scenario = load(GTM / "inputs/vessel_suitability.json")[1]
    scenario.update(water_depth_m=20, lay_method=method)
    catalog = load(GTM / "data/pipelay_vessels.json")
    rows = model.rank_vessels(scenario, catalog)
    assert all(
        row["go_nogo"] == "NO_GO" and row["limiting_drivers"] == ["Lay method"] for row in rows
    )
    catalog["vessels"].reverse()
    assert model.rank_vessels(scenario, catalog) == rows


def test_pipelay_drivers_cover_equipment_limits_cost_and_operability():
    scenario = load(GTM / "inputs/vessel_suitability.json")[1]
    scenario.update(
        departure_angle_deg=2,
        tension_te=251,
        min_stinger_length_m=100,
        pipe_od_in=40,
        min_lay_rate_km_per_day=2.5,
        hs_m=2.1,
        max_cost_units_per_km=0.4,
    )
    rows = model.rank_vessels(scenario, load(GTM / "data/pipelay_vessels.json"))
    barge = next(row for row in rows if row["vessel_id"] == "PLV-002")
    assert set(barge["limiting_drivers"]) == {
        "Departure angle (deg)",
        "Tension (t)",
        "Stinger length (m)",
        "Pipe OD (in)",
        "Lay rate (km/day)",
        "Wave height Hs (m)",
        "Cost (units/km)",
    }


def test_motion_at_decimal_limit_is_inclusive():
    scenario = load(GTM / "inputs/vessel_suitability.json")[0]
    scenario.update(hs_m=1.5, max_heave_m=0.6)
    rows = model.rank_vessels(scenario, load(GTM / "data/csv_hlv_vessels.json"))
    assert rows[0]["go_nogo"] == "GO"
    assert rows[0]["limiting_drivers"] == ["Heave (m)"]


@pytest.mark.parametrize("key", ["_references", "_assumptions", "_version", "_sources"])
def test_missing_source_metadata(key):
    catalog = load(GTM / "data/csv_hlv_vessels.json")
    catalog[key] = None
    with pytest.raises(ValueError):
        model.validate_catalog(catalog)


@pytest.mark.parametrize("url", ["", "file:///local", "https://", "http://example.org"])
def test_source_must_be_a_public_https_link(url):
    catalog = load(GTM / "data/pipelay_vessels.json")
    catalog["_sources"]["PLV-001"]["url"] = url
    with pytest.raises(ValueError, match="PLV-001"):
        model.validate_catalog(catalog)
