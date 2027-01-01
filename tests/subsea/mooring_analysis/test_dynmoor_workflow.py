"""Workflow-level tests for the ``dynmoor_mooring`` routed basename."""

import csv
import math
from pathlib import Path

import pytest

from digitalmodel.dynmoor_mooring import workflow
from digitalmodel.dynmoor_mooring.workflow import router


def _base_config(tmp_path: Path) -> dict:
    return {
        "basename": "dynmoor_mooring",
        "_config_dir_path": str(tmp_path),
        "dynmoor_mooring": {
            "vessel": {
                "lbp_ft": 400.0,
                "beam_ft": 100.0,
                "draft_ft": 10.0,
                "displacement_kips": 20000.0,
                "water_depth_ft": 100.0,
            },
            "line_types": [
                {
                    "segments": [
                        {
                            "material": "chain",
                            "length_ft": 1000.0,
                            "weight_air_lb_ft": 60.0,
                            "area_in2": 10.0,
                            "modulus_ksi": 3000.0,
                            "breaking_strength_kips": 500.0,
                            "size_in": 2.5,
                        }
                    ],
                    "anchor": {
                        "weight_kips": 10.0,
                        "mud_efficiency": 1.0,
                        "sand_efficiency": 1.5,
                    },
                    "vertical_distance_anchor_to_fairlead_ft": 100.0,
                    "bottom_friction_percent": 2.0,
                }
            ],
            "lines": [
                {"type": 1, "fairlead_x_ft": 200.0, "fairlead_y_ft": -50.0,
                 "angle_deg": 300.0, "pretension_percent": 15.0},
                {"type": 1, "fairlead_x_ft": 200.0, "fairlead_y_ft": 50.0,
                 "angle_deg": 60.0, "pretension_percent": 15.0},
                {"type": 1, "fairlead_x_ft": -200.0, "fairlead_y_ft": 50.0,
                 "angle_deg": 120.0, "pretension_percent": 15.0},
                {"type": 1, "fairlead_x_ft": -200.0, "fairlead_y_ft": -50.0,
                 "angle_deg": 240.0, "pretension_percent": 15.0},
            ],
            "offsets": [
                {"surge_ft": 0.0, "sway_ft": 0.0, "yaw_deg": 0.0},
                {"surge_ft": 10.0, "sway_ft": 5.0, "yaw_deg": 1.0},
            ],
            "output_dir": "results",
        },
    }


def _read_csv(path: Path) -> list[dict]:
    with path.open() as stream:
        return list(csv.DictReader(stream))


def test_router_static_outputs(tmp_path):
    cfg = router(_base_config(tmp_path))
    out = cfg["dynmoor_mooring"]
    assert out["method"] == "dynmoor_legacy_static_v610"
    assert out["time_domain_ported"] is False

    # pretension summary matches the legacy binary run of the same deck
    line1 = out["lines"][0]
    assert line1["pretension_kips"] == pytest.approx(75.0, abs=0.05)
    assert line1["horizontal_distance_to_anchor_ft"] == pytest.approx(989.6, abs=0.06)
    assert line1["fairlead_angle_deg"] == pytest.approx(21.5, abs=0.01)
    assert line1["anchor_holding_mud_kips"] == 10.0
    assert line1["anchor_holding_sand_kips"] == 15.0

    tables = _read_csv(tmp_path / "results" / "dynmoor_mooring_dynmoor_line_tables.csv")
    assert len(tables) == 50
    assert float(tables[-1]["horizontal_tension_kips"]) == pytest.approx(500.0)

    offsets = _read_csv(tmp_path / "results" / "dynmoor_mooring_dynmoor_offsets.csv")
    assert len(offsets) == 2
    # symmetric spread at zero offset -> zero restoring force
    assert float(offsets[0]["restoring_surge_kips"]) == pytest.approx(0.0, abs=1e-6)
    # positive surge offset -> negative (restoring) surge force
    assert float(offsets[1]["restoring_surge_kips"]) < 0.0


def test_exported_vertical_anchor_pull_on_sloped_bed(tmp_path):
    cfg = _base_config(tmp_path)
    settings = cfg["dynmoor_mooring"]
    settings["offsets"] = []
    settings["lines"] = [dict(settings["lines"][0], pretension_percent=50)]
    lt = settings["line_types"][0]
    lt.update(vertical_distance_anchor_to_fairlead_ft=80, bottom_slope_deg=5,
              bottom_friction_percent=0)
    lt["segments"][0].update(material="none", length_ft=100, weight_air_lb_ft=10,
                             area_in2=1, modulus_ksi=1000, breaking_strength_kips=2)
    router(cfg)
    rows = _read_csv(tmp_path / "results" / "dynmoor_mooring_dynmoor_line_tables.csv")

    # Independent free-span equilibrium at the prescribed final row load.
    length, depth, weight = 100.0, 80.0, 10.0
    horizontal = 2_000.0
    vertical = weight / 2 * (
        depth * math.sqrt(1 + 4 * horizontal**2 / (weight**2 * (length**2 - depth**2)))
        - length
    )
    assert float(rows[-1]["vertical_anchor_pull_kips"]) == pytest.approx(vertical / 1000)

    # Independent touchdown geometry at prescribed row 11 horizontal load.
    horizontal = 2_000 * (10 / 49)**2
    angle = math.radians(5)
    rise = depth - length * math.sin(angle)
    hanging = (rise * math.sin(angle) + math.sqrt(
        rise**2 + 2 * rise * horizontal / weight * math.cos(angle)
    )) / math.cos(angle)**2
    grounded = length - hanging
    tangent = horizontal / math.cos(angle) - grounded * weight * math.sin(angle)
    assert grounded > 0 and tangent > 0
    assert float(rows[10]["vertical_anchor_pull_kips"]) == pytest.approx(
        tangent * math.sin(angle) / 1000
    )


def test_exported_vertical_pull_after_row_edit(tmp_path, monkeypatch):
    build_table = workflow.build_line_table

    def build_updated_table(line_type):
        table = build_table(line_type)
        table.p[-1] = 2500.0
        return table

    monkeypatch.setattr(workflow, "build_line_table", build_updated_table)
    router(_base_config(tmp_path))
    rows = _read_csv(tmp_path / "results" / "dynmoor_mooring_dynmoor_line_tables.csv")
    assert float(rows[-1]["vertical_anchor_pull_kips"]) == pytest.approx(2.5)


def test_router_passing_ship(tmp_path):
    cfg = _base_config(tmp_path)
    cfg["dynmoor_mooring"]["vessel"].update(
        {"lbp_ft": 600.0, "draft_ft": 30.0, "displacement_kips": 30000.0,
         "water_depth_ft": 50.0}
    )
    cfg["dynmoor_mooring"]["line_types"][0][
        "vertical_distance_anchor_to_fairlead_ft"
    ] = 50.0
    cfg["dynmoor_mooring"]["passing_ship"] = {
        "mode": "parallel",
        "nsteps": 300,
        "start_step": 10,
        "direction": -1.0,
        "speed_knots": 6.0,
        "separation_ft": 300.0,
        "passing_length_ft": 650.0,
        "passing_beam_ft": 100.0,
        "current_knots": 0.5,
        "current_direction_deg": 0.0,
        "moored_midship_area_ft2": 3000.0,
        "passing_midship_area_ft2": 3200.0,
    }
    # R2 must give the overrides needed to reproduce the legacy deck below.
    pack = Path(workflow.__file__).parent / "docs" / "agent-pack.md"
    r2 = next(row for row in pack.read_text(encoding="utf-8").splitlines()
              if row.startswith("| R2 regression |"))
    settings = cfg["dynmoor_mooring"]
    for key in ("lbp_ft", "draft_ft", "displacement_kips", "water_depth_ft"):
        assert f"`{key}={settings['vessel'][key]:g}`" in r2
    key = "vertical_distance_anchor_to_fairlead_ft"
    assert f"`{key}={settings['line_types'][0][key]:g}`" in r2

    out = router(cfg)["dynmoor_mooring"]
    rows = _read_csv(tmp_path / "results" / "dynmoor_mooring_dynmoor_passing_ship.csv")
    assert len(rows) == 237  # matches the legacy .PAS row count
    peak = out["passing_ship_peak_abs"]
    # legacy binary printed |sway| up to 37.4 kips near x/L = 0 and |yaw|
    # up to ~3.4e3 kip-ft near |x/L| = 0.36 for this deck
    assert peak["sway_kips"] == pytest.approx(37.4, abs=0.5)
    assert peak["yaw_kip_ft"] == pytest.approx(3400.0, rel=0.05)


def test_router_time_domain_not_ported(tmp_path):
    cfg = _base_config(tmp_path)
    cfg["dynmoor_mooring"]["time_domain"] = {"nsteps": 100}
    with pytest.raises(NotImplementedError, match="time_domain"):
        router(cfg)


def test_router_validation_errors(tmp_path):
    cfg = _base_config(tmp_path)
    del cfg["dynmoor_mooring"]["line_types"]
    with pytest.raises(ValueError, match="line_types"):
        router(cfg)

    cfg = _base_config(tmp_path)
    cfg["dynmoor_mooring"]["lines"][0]["type"] = 4
    with pytest.raises(ValueError, match="type"):
        router(cfg)


def _chain_case(tmp_path, lengths=(1000,), pretension=15):
    cfg = _base_config(tmp_path)
    settings = cfg["dynmoor_mooring"]
    settings["vessel"].update(water_depth_ft=50, draft_ft=30, lbp_ft=600, displacement_kips=30000)
    settings["lines"] = [dict(settings["lines"][0], pretension_percent=pretension)]
    settings["offsets"] = [{}]
    line = settings["line_types"][0]
    line["vertical_distance_anchor_to_fairlead_ft"] = 50
    line["segments"] = [dict(line["segments"][0], length_ft=x) for x in lengths]
    return cfg


@pytest.mark.parametrize("lengths", [(500, 496, 4), (900, 4, 96), (500, 400, 100)])
def test_uniform_chain_preserves_span_across_splits(tmp_path, lengths):
    reference = router(_chain_case(tmp_path))["dynmoor_mooring"]["lines"][0]
    out = router(_chain_case(tmp_path, lengths))["dynmoor_mooring"]
    span = out["lines"][0]["horizontal_distance_to_anchor_ft"]
    assert span == pytest.approx(reference["horizontal_distance_to_anchor_ft"])
    assert span == pytest.approx(997.96, abs=0.01)
    assert out["offsets_evaluated"][0]["line_1_tension_kips"] == pytest.approx(500 * 0.15)


@pytest.mark.parametrize("lengths", [(500, 496, 4), (900, 4, 96)])
def test_short_segment_with_junction_load_cannot_be_merged(tmp_path, lengths):
    cfg = _chain_case(tmp_path, lengths)
    cfg["dynmoor_mooring"]["line_types"][0]["clump_weight_kips"] = 1
    with pytest.raises(ValueError, match="5 ft"):
        router(cfg)


@pytest.mark.parametrize("field, value", [("pile_height_ft", 20), ("bottom_slope_deg", 2)])
def test_multisegment_geometry_is_never_ignored(tmp_path, field, value):
    cfg = _chain_case(tmp_path, (500, 500))
    cfg["dynmoor_mooring"]["line_types"][0][field] = value
    with pytest.raises(ValueError, match=field):
        router(cfg)


def test_negative_side_fender_gap(tmp_path):
    cfg = _chain_case(tmp_path)
    cfg["dynmoor_mooring"].update(
        offsets=[{}, {"sway_ft": -0.5}],
        fenders={"side": -1, "curves": [{
            "initial_gap_ft": 0.2, "deflections_ft": [0.7, 2.8, 3.5, 4.2],
            "forces_kips": [43.9, 175.7, 219.7, 263.6],
        }]},
    )
    free, engaged = router(cfg)["dynmoor_mooring"]["offsets_evaluated"]
    assert free["fender_sway_kips"] == 0
    assert engaged["fender_sway_kips"] == pytest.approx(43.9 * (0.5 - 0.2) / 0.7)


@pytest.mark.parametrize("percent", [1.1, 0.522])
def test_zero_offset_recovers_requested_tension(tmp_path, percent):
    out = router(_chain_case(tmp_path, pretension=percent))["dynmoor_mooring"]
    row = out["offsets_evaluated"][0]
    assert row["line_1_tension_kips"] == pytest.approx(500 * percent / 100)
    if percent == 0.522:  # hanging weight = 50 ft x 60 lb/ft x 0.87
        assert row["line_1_horizontal_kips"] == pytest.approx(0, abs=1e-10)
        assert out["lines"][0]["horizontal_distance_to_anchor_ft"] == 1000 - 50
        assert out["lines"][0]["fairlead_angle_deg"] == pytest.approx(90)


@pytest.mark.parametrize("field, value", [("width_ft", -600), ("height_ft", 0), ("width_ft", math.inf)])
def test_wind_area_dimensions(tmp_path, field, value):
    cfg = _chain_case(tmp_path)
    area = {"width_ft": 600, "height_ft": 25, "vca_above_keel_ft": 40, field: value}
    cfg["dynmoor_mooring"]["wind"] = {"speed_knots": 30, "direction_deg": 90, "lateral_areas": [area]}
    with pytest.raises(ValueError, match=field):
        router(cfg)


@pytest.mark.parametrize("draft", [50, 55])
def test_perpendicular_pass_requires_clearance(tmp_path, draft):
    cfg = _chain_case(tmp_path)
    cfg["dynmoor_mooring"]["passing_ship"] = {
        "mode": "perpendicular", "speed_knots": 6, "separation_ft": 400,
        "passing_length_ft": 650, "passing_beam_ft": 100, "passing_draft_ft": draft,
        "passing_displacement_kips": 45000,
    }
    with pytest.raises(ValueError, match="passing_draft_ft"):
        router(cfg)


def test_engine_routes_basename():
    from digitalmodel import engine as engine_module

    source = Path(engine_module.__file__).read_text()
    assert 'basename == "dynmoor_mooring"' in source
