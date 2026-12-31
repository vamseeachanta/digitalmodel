# ABOUTME: TDD tests for typical-ship rudder-induced yaw moment sweeps.
# ABOUTME: Locks YAML, sign convention, outputs, charts, and provenance for issue #2564.

import csv
import json
import math
import zipfile
from importlib import resources
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.naval_architecture.maneuverability import rudder_normal_force


# Reuse the same isolated build when xdist groups these modules.
pytestmark = pytest.mark.xdist_group(name="wheel_build")


BASE_RUDDER_KWARGS = {
    "velocity_m_s": 5.0,
    "rho_kg_m3": 1025.0,
    "rudder_area_m2": 20.0,
    "rudder_span_m": 5.0,
    "rudder_angle_deg": 10.0,
    "behind_hull": False,
}


def test_existing_rudder_normal_force_positive_angle_precondition():
    scalar_normal_force_N = rudder_normal_force(**BASE_RUDDER_KWARGS)
    assert scalar_normal_force_N > 0


def test_yaw_moment_positive_angle_stern_rudder_declared_port_mapping():
    from digitalmodel.naval_architecture.yaw_moment import rudder_yaw_moment

    result = rudder_yaw_moment(
        **BASE_RUDDER_KWARGS,
        x_rudder_from_cg_m=-45.0,
        positive_force_direction="port",
    )

    assert result.scalar_normal_force_N > 0
    assert result.transverse_force_N > 0
    assert result.yaw_moment_Nm < 0
    assert result.yaw_moment_Nm == pytest.approx(result.transverse_force_N * -45.0)
    assert result.metadata["sign_convention"]["positive_yaw_moment"] == "bow_to_port"


def test_yaw_moment_starboard_mapping_flips_transverse_force_and_moment():
    from digitalmodel.naval_architecture.yaw_moment import rudder_yaw_moment

    port = rudder_yaw_moment(
        **BASE_RUDDER_KWARGS,
        x_rudder_from_cg_m=-45.0,
        positive_force_direction="port",
    )
    starboard = rudder_yaw_moment(
        **BASE_RUDDER_KWARGS,
        x_rudder_from_cg_m=-45.0,
        positive_force_direction="starboard",
    )

    assert starboard.scalar_normal_force_N == pytest.approx(port.scalar_normal_force_N)
    assert starboard.transverse_force_N == pytest.approx(-port.transverse_force_N)
    assert starboard.yaw_moment_Nm == pytest.approx(-port.yaw_moment_Nm)


def test_yaw_moment_zero_rudder_angle_is_zero():
    from digitalmodel.naval_architecture.yaw_moment import rudder_yaw_moment

    result = rudder_yaw_moment(
        velocity_m_s=5.0,
        rho_kg_m3=1025.0,
        rudder_area_m2=20.0,
        rudder_span_m=5.0,
        rudder_angle_deg=0.0,
        x_rudder_from_cg_m=-45.0,
        behind_hull=False,
    )
    assert result.scalar_normal_force_N == pytest.approx(0.0)
    assert result.yaw_moment_Nm == pytest.approx(0.0)


def test_yaw_moment_scales_with_speed_squared():
    from digitalmodel.naval_architecture.yaw_moment import rudder_yaw_moment

    low = rudder_yaw_moment(**BASE_RUDDER_KWARGS, x_rudder_from_cg_m=-45.0)
    high = rudder_yaw_moment(
        **{**BASE_RUDDER_KWARGS, "velocity_m_s": 10.0},
        x_rudder_from_cg_m=-45.0,
    )
    assert high.yaw_moment_Nm == pytest.approx(4.0 * low.yaw_moment_Nm)


def test_yaw_moment_uses_keyword_call_to_rudder_normal_force(monkeypatch):
    import digitalmodel.naval_architecture.yaw_moment as module

    captured = {}

    def fake_rudder_normal_force(**kwargs):
        captured.update(kwargs)
        return 3.0

    monkeypatch.setattr(module, "rudder_normal_force", fake_rudder_normal_force)
    result = module.rudder_yaw_moment(
        velocity_m_s=5.0,
        rho_kg_m3=1025.0,
        rudder_area_m2=20.0,
        rudder_span_m=5.0,
        rudder_angle_deg=10.0,
        x_rudder_from_cg_m=-45.0,
        behind_hull=False,
    )

    assert captured == BASE_RUDDER_KWARGS
    assert result.yaw_moment_Nm == pytest.approx(-135.0 * math.cos(math.radians(10)))


def test_load_packaged_typical_ship_yaml_with_importlib_resources():
    resource = resources.files("digitalmodel.naval_architecture.data").joinpath(
        "yaw_moment_typical_ship.yml"
    )
    with resource.open("r", encoding="utf-8") as stream:
        payload = yaml.safe_load(stream)

    assert payload["case"]["id"] == "typical_single_screw_ship"
    assert payload["outputs"]["charts"]["required"] == [
        "yaw_moment_vs_rudder_angle_by_speed",
        "yaw_moment_vs_speed_by_rudder_angle",
        "transverse_force_vs_rudder_angle_by_speed",
        "yaw_moment_speed_angle_heatmap",
    ]


def test_packaged_yaml_in_built_distribution(naval_wheel):
    with zipfile.ZipFile(naval_wheel) as archive:
        assert (
            "digitalmodel/naval_architecture/data/yaw_moment_typical_ship.yml"
            in archive.namelist()
        )
        assert (
            "digitalmodel/subsea/cross_sections/fixtures/66kv_inter_array_cable.yml"
            in archive.namelist()
        )


def test_load_user_yaml_from_explicit_path(tmp_path):
    from digitalmodel.naval_architecture.yaw_moment import load_yaw_moment_input

    source = resources.files("digitalmodel.naval_architecture.data").joinpath(
        "yaw_moment_typical_ship.yml"
    )
    user_path = tmp_path / "case.yml"
    user_path.write_text(source.read_text(encoding="utf-8"), encoding="utf-8")

    config = load_yaw_moment_input(user_path)
    assert config.case_id == "typical_single_screw_ship"


def test_load_typical_ship_yaml_converts_knots():
    from digitalmodel.naval_architecture.yaw_moment import KNOT_TO_M_PER_S, load_packaged_typical_ship_yaml

    config = load_packaged_typical_ship_yaml()
    assert config.speeds_m_s[2] == pytest.approx(5.0 * KNOT_TO_M_PER_S)
    assert config.speeds_kn[2] == pytest.approx(5.0)


def test_sweep_cardinality_matches_grid():
    from digitalmodel.naval_architecture.yaw_moment import load_packaged_typical_ship_yaml, run_yaw_moment_sweep

    config = load_packaged_typical_ship_yaml()
    result = run_yaw_moment_sweep(config)
    assert len(result["rows"]) == 35


def test_zero_speed_all_angles_are_zero_force_and_moment():
    from digitalmodel.naval_architecture.yaw_moment import load_packaged_typical_ship_yaml, run_yaw_moment_sweep

    result = run_yaw_moment_sweep(load_packaged_typical_ship_yaml())
    zero_rows = [row for row in result["rows"] if row["speed_m_s"] == 0.0]
    assert zero_rows
    assert all(row["scalar_normal_force_N"] == pytest.approx(0.0) for row in zero_rows)
    assert all(row["yaw_moment_Nm"] == pytest.approx(0.0) for row in zero_rows)


def test_write_results_csv_json_and_required_chart_manifest(tmp_path):
    from digitalmodel.naval_architecture.yaw_moment import (
        CSV_HEADERS,
        REQUIRED_CHARTS,
        load_packaged_typical_ship_yaml,
        run_yaw_moment_sweep,
        write_yaw_moment_results,
    )

    config = load_packaged_typical_ship_yaml()
    result = run_yaw_moment_sweep(config)
    manifest = write_yaw_moment_results(result, tmp_path, table_formats=("csv", "json"), chart_formats=("png", "html"))

    with open(manifest["tables"]["csv"], newline="", encoding="utf-8") as stream:
        reader = csv.reader(stream)
        assert next(reader) == CSV_HEADERS
    with open(manifest["tables"]["json"], encoding="utf-8") as stream:
        payload = json.load(stream)
    assert set(payload) == {"metadata", "provenance", "rows", "artifacts"}
    assert payload["metadata"]["units"]["yaw_moment_Nm"] == "N*m"
    assert payload["metadata"]["sign_convention"]["positive_force_direction"] == "port"
    assert "code_id" not in payload["provenance"]
    assert set(manifest["charts"]) == set(REQUIRED_CHARTS)

    for chart_name in REQUIRED_CHARTS:
        png = manifest["charts"][chart_name]["png"]
        html = manifest["charts"][chart_name]["html"]
        assert png.read_bytes().startswith(b"\x89PNG")
        html_text = html.read_text(encoding="utf-8")
        assert chart_name.replace("_", " ").title() in html_text
        assert "Plotly.newPlot" in html_text


def test_yaw_moment_heatmap_grid_shape():
    from digitalmodel.naval_architecture.yaw_moment import build_yaw_moment_heatmap_grid, load_packaged_typical_ship_yaml, run_yaw_moment_sweep

    config = load_packaged_typical_ship_yaml()
    result = run_yaw_moment_sweep(config)
    grid = build_yaw_moment_heatmap_grid(result["rows"])
    assert len(grid["z"]) == len(config.speeds_m_s)
    assert all(len(row) == len(config.rudder_angles_deg) for row in grid["z"])


@pytest.mark.parametrize(
    "field,value",
    [
        ("velocity_m_s", -0.1),
        ("rho_kg_m3", 0.0),
        ("rho_kg_m3", math.nan),
        ("rudder_angle_deg", math.inf),
        ("rudder_area_m2", 0.0),
        ("rudder_span_m", 0.0),
        ("x_rudder_from_cg_m", math.nan),
    ],
)
def test_invalid_inputs_rejected(field, value):
    from digitalmodel.naval_architecture.yaw_moment import rudder_yaw_moment

    kwargs = {
        **BASE_RUDDER_KWARGS,
        "x_rudder_from_cg_m": -45.0,
    }
    kwargs[field] = value
    with pytest.raises(ValueError):
        rudder_yaw_moment(**kwargs)


def test_yaw_uses_transverse_projection():
    from digitalmodel.naval_architecture.yaw_moment import rudder_yaw_moment

    # Pollalis et al. (2016), section 2.3, normal force projected onto y.
    result = rudder_yaw_moment(
        **{**BASE_RUDDER_KWARGS, "rudder_angle_deg": 30}, x_rudder_from_cg_m=-45
    )
    assert result.yaw_moment_Nm == pytest.approx(-45 * 280502.232 * math.cos(math.pi / 6))


def test_published_yaw_example_matches_projected_load():
    from digitalmodel.naval_architecture.yaw_moment import rudder_yaw_moment

    result = rudder_yaw_moment(**BASE_RUDDER_KWARGS, x_rudder_from_cg_m=np.int32(-45))
    # AR = 5²/20. Use sin(2δ)/2 for the transverse part of the lift law.
    force = 0.5 * 1025 * 5**2 * 20 * (6.13 * 1.25 / 3.5) * math.sin(math.pi / 9) / 2
    assert result.transverse_force_N == pytest.approx(force, abs=1e-8)
    assert result.yaw_moment_Nm == pytest.approx(-45 * force, abs=1e-7)

    page = Path(__file__).resolve().parents[2] / "docs/domains/marine-engineering/yaw-moment-sweep.md"
    sample = page.read_text(encoding="utf-8").split("## Sample working example")[1].split("## ")[0]
    assert f"= {result.scalar_normal_force_N:.3f} N" in sample
    assert f"= {result.transverse_force_N:.3f} N" in sample
    assert f"= {result.yaw_moment_Nm:.3f} N*m" in sample
    assert f"= {result.yaw_moment_Nm / 1000:.3f} kN*m" in sample


@pytest.mark.parametrize("field", [
    "velocity_m_s", "rho_kg_m3", "rudder_area_m2", "rudder_span_m",
    "rudder_angle_deg", "x_rudder_from_cg_m",
])
def test_yaw_refuses_coerced_scalars(field):
    from digitalmodel.naval_architecture.yaw_moment import rudder_yaw_moment

    kwargs = dict(BASE_RUDDER_KWARGS, x_rudder_from_cg_m=-45.0)
    for value in (True, np.bool_(True), np.ma.masked, math.nan, None,
                  np.timedelta64(1, "ns"), np.datetime64("2020-01-01"),
                  np.complex128(1j), "5", "bad"):
        with pytest.raises((TypeError, ValueError), match=field):
            rudder_yaw_moment(**{**kwargs, field: value})


@pytest.mark.parametrize("value", ["false", 1, np.bool_(False), None])
def test_yaw_requires_explicit_boolean_flag(value):
    from digitalmodel.naval_architecture.yaw_moment import rudder_yaw_moment

    with pytest.raises(ValueError, match="behind_hull"):
        rudder_yaw_moment(**dict(BASE_RUDDER_KWARGS, behind_hull=value), x_rudder_from_cg_m=-45)


@pytest.mark.parametrize("section,field", [
    ("rudder", "area_m2"), ("rudder", "span_m"), ("rudder", "x_from_cg_m"),
    ("environment", "rho_kg_m3"),
])
def test_yaw_sweep_refuses_boolean_dimensions(section, field):
    from digitalmodel.naval_architecture import yaw_moment as yaw

    payload = yaw.load_packaged_typical_ship_yaml().raw
    payload[section][field] = True
    with pytest.raises((TypeError, ValueError), match=field):
        yaw.validate_yaw_moment_input(payload)


@pytest.mark.parametrize("values", ["10", [], [True], ["10"]])
@pytest.mark.parametrize("field", ["speeds", "rudder_angles_deg"])
def test_yaw_numeric_sweep(field, values):
    from digitalmodel.naval_architecture import yaw_moment as yaw

    payload = yaw.load_packaged_typical_ship_yaml().raw
    if field == "speeds":
        payload["sweep"][field]["values"] = values
    else:
        payload["sweep"][field] = values
    with pytest.raises(ValueError):
        yaw.validate_yaw_moment_input(payload)
