# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""S-lay stinger and tensioner blocks for the OrcaFlex modular generator (#7300).

Comparator: the E01 simple-geometry support path (origin, sections, supports) is
re-read here from the public Orcina E01 model held in this repository
(``06_vessels.yml``, Vessel1). The E02 tension is the sum of the final-stage
specified tensions of the two winches on the pipe, ``Pipe Tensioner1`` and
``Pipe Tensioner2`` (2 x 240 = 480 kN, ``12_winches.yml``), already checked by
``test_pipelay_installation_7300.py``.
"""

import json
import math
import shutil
from pathlib import Path
from types import SimpleNamespace

import pytest
import yaml

from digitalmodel.data_systems import pipelay_cases
from digitalmodel.data_systems.engineering_databases import CatalogueValidationError
from digitalmodel.solvers.orcaflex.modular_generator.builders.vessel_builder import (
    VesselBuilder,
)
from digitalmodel.solvers.orcaflex.modular_generator.schema.equipment import (
    Stinger,
    Tensioner,
)

ROOT = Path(__file__).resolve().parents[2]
DIRECTORY = ROOT / "data/pipelay_installation"
E01 = (ROOT / "docs/domains/orcaflex/examples/modular/E01/E01 Simple geometry stinger"
       / "includes/06_vessels.yml")


def _source_vessel():
    vessels = yaml.safe_load(E01.read_text(encoding="utf-8"))["Vessels"]
    (vessel,) = [v for v in vessels if v["Name"] == "Vessel1"]
    return vessel


def test_e01_support_path_is_the_source_vessel_support_path():
    source = _source_vessel()
    row = pipelay_cases.pipelay_row("e01-simple-stinger")
    path = row["support_path"]
    assert source["SupportGeometrySpecification"] == "Simple"
    assert path["origin_position_m"] == source["SupportPathOriginPos"]
    assert path["origin_orientation_deg"] == source["SupportPathOriginOrientation"]
    sections = source["SupportPathSectionLength, SupportPathSectionBendRadius"]
    assert sections == [[20, "Infinity"], [100, 150]]
    assert row["stinger"] == {"straight_length_m": 20.0, "curved_length_m": 100.0,
                              "radius_m": 150.0}
    supports = source["SupportType, SupportArclength, SupportzOffset"]
    assert [[s["support_type"], s["arc_length_m"], s["z_offset_m"]]
            for s in path["supports"]] == supports
    assert len(supports) == 11


def test_e01_stinger_block_moves_the_origin_to_the_curve_start():
    block = pipelay_cases.slay_stinger("e01-simple-stinger")
    stinger = Stinger.model_validate(block["stinger"])
    assert stinger.radius == 150.0
    assert stinger.firing_line_length == 20.0
    assert stinger.firing_line_spacing == 5.0
    assert [(s.length, s.bend_radius) for s in stinger.sections] == [(100.0, 150.0)]
    # Source origin x = -30 m, path heading aft (orientation 180 deg): the curve
    # starts 20 m aft, at x = -50 m.
    assert stinger.origin_position == [-50.0, 0.0, 9.0]
    # Source curve arclengths 0, 12, ..., 84 m with a 1 m path-normal offset; the
    # writer moves each roller so that a vertical offset lands on that position
    # (test_pipelay_zoffset_7300.py): sin(theta') = (R + z) sin(theta) / R.
    expected = [150.0 * math.asin(151.0 * math.sin(s / 150.0) / 150.0)
                for s in (0, 12, 24, 36, 48, 60, 72, 84)]
    assert [r.arc_length for r in stinger.rollers] == pytest.approx(expected, rel=1e-12)
    assert stinger.rollers[0].z_offset == pytest.approx(1.0, rel=1e-12)
    assert {r.support_type for r in stinger.rollers} == {"U Support Single Section"}
    assert block["source"].startswith("Orcina")


def test_e01_generated_supports_hold_every_source_station_plus_the_path_origin():
    stinger = Stinger.model_validate(
        pipelay_cases.slay_stinger("e01-simple-stinger")["stinger"])
    holder = SimpleNamespace(spec=SimpleNamespace(pipeline=SimpleNamespace(name="Pipe")))
    supports = VesselBuilder._build_support_path(holder, stinger, 0.0)["Supports"]
    # Firing-line supports lie on the straight; back to source arclength s = -30 - x.
    straight = sorted(round(-30.0 - s["SupportPosition"][0], 6) for s in supports
                      if s["SupportPosition"][0] > -50.0 + 1e-9)
    assert straight == [0.0, 5.0, 10.0, 15.0]
    assert len(supports) == 12
    block = pipelay_cases.slay_stinger("e01-simple-stinger")
    assert any("arclength 0 m" in note for note in block["notes"])


def test_e02_tensioner_block_is_the_set_tension_without_a_capacity():
    block = pipelay_cases.slay_tensioner("e02-hinged-stinger-piggyback")
    tensioner = Tensioner.model_validate(block["tensioner"])
    assert tensioner.tension_value == pytest.approx(480.0)
    assert tensioner.capacity_kn is None
    assert tensioner.capacity_check()["status"] == "NOT_EVALUATED"
    assert any("not established" in note for note in block["notes"])


@pytest.mark.parametrize("row_id", ["e01-simple-stinger", "e04-articulated-stinger",
                                    "e01-explicit-stinger"])
def test_tensioner_is_refused_when_the_example_fixes_the_pipe_end(row_id):
    with pytest.raises(ValueError, match="not established"):
        pipelay_cases.slay_tensioner(row_id)


@pytest.mark.parametrize("row_id", ["e02-hinged-stinger-piggyback",
                                    "e03-detailed-hinged-stinger",
                                    "e04-articulated-stinger", "e01-explicit-stinger"])
def test_stinger_is_refused_without_a_simple_vessel_support_path(row_id):
    with pytest.raises(ValueError, match="no simple vessel support path"):
        pipelay_cases.slay_stinger(row_id)


def test_loader_refuses_a_support_beyond_the_path_length(tmp_path):
    copy = tmp_path / "catalogue"
    shutil.copytree(DIRECTORY, copy)
    data = json.loads((copy / "data.json").read_text(encoding="utf-8"))
    (row,) = [r for r in data["records"] if r["id"] == "e01-simple-stinger"]
    row["support_path"]["supports"][-1]["arc_length_m"] = 121.0
    (copy / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(CatalogueValidationError, match="support arclength"):
        pipelay_cases.load_pipelay_installation(copy)


def test_loader_refuses_supports_out_of_order(tmp_path):
    copy = tmp_path / "catalogue"
    shutil.copytree(DIRECTORY, copy)
    data = json.loads((copy / "data.json").read_text(encoding="utf-8"))
    (row,) = [r for r in data["records"] if r["id"] == "e01-simple-stinger"]
    supports = row["support_path"]["supports"]
    supports[0], supports[1] = supports[1], supports[0]
    (copy / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(CatalogueValidationError, match="support arclengths must increase"):
        pipelay_cases.load_pipelay_installation(copy)
