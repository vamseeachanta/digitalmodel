"""Orcina E01 (11.5e), 06_vessels.yml, Vessel1 Supports, stations 5–11."""

import json
import math
import shutil
from pathlib import Path
from types import SimpleNamespace

import pytest
import yaml

from digitalmodel.data_systems import pipelay_cases as cases
from digitalmodel.solvers.orcaflex.modular_generator.builders.vessel_builder import (
    VesselBuilder,
)
from digitalmodel.solvers.orcaflex.modular_generator.schema.equipment import (
    Stinger,
    StingerRoller,
)

EXPLICIT = "e01-explicit-stinger"
SIMPLE = "e01-simple-stinger"
SOURCE = (Path(__file__).resolve().parents[2] / "docs/domains/orcaflex/examples/modular"
          / "E01/E01 Explicit geometry stinger/includes/06_vessels.yml")


def _centreline():
    vessel = yaml.safe_load(SOURCE.read_text(encoding="utf-8"))["Vessels"][0]
    frame = vessel["SupportCoordinateSystems"][1]
    assert frame["SupportCoordinateSystemPos"] == [-50, 0, 6.5]
    assert frame["SupportCoordinateSystemOrientation"] == [180, 0, 0]
    return [s for s in vessel["Supports"]
            if s["SupportCoordinateSystem"] == frame["SupportCoordinateSystemName"]
            and s["SupportPosition"][1] == 0]


def test_explicit_circle_against_positions_and_companion_path():
    row = cases.pipelay_row(EXPLICIT)
    points = row["explicit_centreline"]
    source = _centreline()
    assert len(points) == len(source) == 7
    for point, support in zip(points, source):
        assert [point["x_m"], 0, point["z_m"]] == support["SupportPosition"]
        assert [0, point["pitch_deg"], 0] == support["SupportOrientation"]

    # Independent three-point circumradius abc/(4 area), using only positions.
    a, b, c = [source[i]["SupportPosition"] for i in (0, 3, 6)]
    twice_area = abs((b[0] - a[0]) * (c[2] - a[2]) - (b[2] - a[2]) * (c[0] - a[0]))
    radius = math.dist(a, b) * math.dist(b, c) * math.dist(c, a) / (2 * twice_area)
    arc = cases.base_case_spec(EXPLICIT)["structure"]["explicit_support_arc"]
    assert arc["radius_m"] == pytest.approx(radius, abs=1e-6)
    simple = cases.pipelay_row(SIMPLE)
    assert simple["stinger"]["radius_m"] == 150
    assert {s["z_offset_m"] for s in simple["support_path"]["supports"]} == {1}
    assert arc["radius_m"] == pytest.approx(151, abs=1e-6)
    assert arc["max_centre_error_m"] < 1e-8
    assert row["stinger"]["radius_m"] is None
    assert "assumed" in arc["basis"]


def test_original_path_angle_survives_offset_rewrite_in_vessel_axes():
    block = cases.slay_stinger(SIMPLE)["stinger"]
    stinger = Stinger.model_validate(yaml.safe_load(yaml.safe_dump(block)))
    holder = SimpleNamespace(spec=SimpleNamespace(pipeline=SimpleNamespace(name="Pipe")))
    vessel = VesselBuilder._build_support_path(holder, stinger, 0)
    assert vessel["SupportCoordinateSystems"][0]["SupportCoordinateSystemOrientation"] == [0, 0, 0]
    supports = vessel["Supports"]
    assert len(supports) == 12
    assert all(s["SupportOrientation"] == [180, 0, 0] for s in supports[:5])
    for written, source in zip(supports[5:], _centreline(), strict=True):
        x, _, z = source["SupportPosition"]
        assert written["SupportPosition"] == pytest.approx([-50 - x, 0, 6.5 + z], abs=0.0005)
        pitch = source["SupportOrientation"][1]
        assert written["SupportOrientation"] == pytest.approx([180, pitch, 0], abs=1e-8)
    # s = 104 m, straight = 20 m. Use 84/150 rad, even though the
    # vertical-offset representation shifts the final roller beyond 84 m.
    assert stinger.rollers[-1].arc_length > 84
    assert supports[-1]["SupportOrientation"][1] == pytest.approx(32.08563653, abs=1e-8)


@pytest.mark.parametrize("bad", [None, True, "5", math.nan, math.inf, -1, 91])
def test_invalid_pitch_refused_by_catalogue_and_generator(tmp_path, bad):
    with pytest.raises(ValueError, match="pitch_deg"):
        StingerRoller(arc_length=0, pitch_deg=bad)
    _reject_point(tmp_path, pitch_deg=bad)


@pytest.mark.parametrize("bad", [None, True, "180", math.nan, math.inf, -1, 360])
def test_invalid_heading_is_refused(bad):
    with pytest.raises(ValueError, match="heading_deg"):
        StingerRoller(arc_length=0, heading_deg=bad)


@pytest.mark.parametrize("bad", [None, True, "150", math.nan, math.inf, -1, 0])
def test_invalid_stinger_radius_is_refused(bad):
    with pytest.raises(ValueError, match="radius"):
        Stinger(radius=bad)


def test_legacy_rollers_remain_level():
    roller = StingerRoller(arc_length=10)
    assert (roller.heading_deg, roller.pitch_deg) == (0, 0)


def _reject_point(tmp_path, **values):
    directory = shutil.copytree(cases.DEFAULT_CATALOGUE, tmp_path / "catalogue")
    path = directory / "data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    row = next(r for r in data["records"] if r["id"] == EXPLICIT)
    row["explicit_centreline"][3].update(values)
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(cases.CatalogueValidationError):
        cases.load_pipelay_installation(directory)


@pytest.mark.parametrize("change", [{"x_m": 47.5}, {"z_m": -4}, {"pitch_deg": 18},
                                     {"pitch_deg": 1}, {"x_m": -1}, {"x_m": 1e308}])
def test_inconsistent_or_unordered_centreline_is_refused(tmp_path, change):
    _reject_point(tmp_path, **change)


def test_matrix_cannot_overwrite_derived_radius():
    with pytest.raises(ValueError, match="derived"):
        cases.expand_matrix(EXPLICIT, {"structure.explicit_support_arc.radius_m": [150]})
