# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Support-type geometry written by the modular generator (#7300).

Comparator: the ``SupportTypes`` entries of the public Orcina E01 to E04
models held in this repository (``includes/01_general.yml``), re-read here.
Geometry, diameter, the U, V and flat lengths and angle, and the normal and
shear stiffness must reach the generated ``13_supports.yml`` entry unchanged.
Source and generated model both use UnitsSystem SI, so the stiffness numbers
are copied without conversion; their per-length basis is not established.
"""

import datetime
from pathlib import Path
from types import SimpleNamespace

import numpy as np
import pytest
import yaml
from pydantic import ValidationError

from digitalmodel.data_systems import pipelay_cases
from digitalmodel.solvers.orcaflex.modular_generator.builders.supports_builder import (
    SupportsBuilder,
)
from digitalmodel.solvers.orcaflex.modular_generator.schema.equipment import (
    Equipment,
    SupportTypeGeometry,
)

ROOT = Path(__file__).resolve().parents[2]
MODELS = ROOT / "docs/domains/orcaflex/examples/modular"
SOURCES = {
    "e01-simple-stinger": MODELS / "E01/E01 Simple geometry stinger/includes/01_general.yml",
    "e01-explicit-stinger": MODELS / "E01/E01 Explicit geometry stinger/includes/01_general.yml",
    "e02-hinged-stinger-piggyback":
        MODELS / "E02/E02 Rigid hinged stinger with piggyback line/includes/01_general.yml",
    "e03-detailed-hinged-stinger": MODELS / "E03/E03 Detailed hinged stinger/includes/01_general.yml",
    "e04-articulated-stinger": MODELS / "E04/E04 Articulated stinger/includes/01_general.yml",
}
GEOMETRY_KEYS = ("Geometry", "Diameter", "FlatSupportLength", "USupportHorizontalLength",
                 "USupportVerticalLength", "VSupportLength", "VSupportAngle",
                 "NormalStiffness", "ShearStiffness")


def _source(row_id):
    return {s["Name"]: s for s in
            yaml.safe_load(SOURCES[row_id].read_text(encoding="utf-8"))["SupportTypes"]}


def _build(equipment):
    builder = SupportsBuilder.__new__(SupportsBuilder)
    builder.spec = SimpleNamespace(equipment=equipment)
    builder._register_entity = lambda *args: None
    return {entry["Name"]: entry for entry in builder.build()["SupportTypes"]}


@pytest.mark.parametrize("row_id", sorted(SOURCES))
def test_generated_support_types_carry_the_source_geometry(row_id):
    blocks = pipelay_cases.support_type_blocks(row_id)
    equipment = Equipment.model_validate({"support_types": blocks})
    written = _build(equipment)
    source = _source(row_id)
    assert set(source) <= set(written)
    for name, entry in source.items():
        expected = {k: float(v) if k != "Geometry" else v
                    for k, v in entry.items() if k in GEOMETRY_KEYS}
        got = {k: v for k, v in written[name].items() if k in GEOMETRY_KEYS}
        assert got == expected, name


def test_e01_stinger_block_carries_its_roller_support_geometry():
    block = pipelay_cases.slay_stinger("e01-simple-stinger")
    equipment = Equipment.model_validate(
        {"stinger": block["stinger"], "support_types": block["support_types"]})
    entry = _build(equipment)["U Support Single Section"]
    assert (entry["Geometry"], entry["Diameter"], entry["USupportHorizontalLength"],
            entry["USupportVerticalLength"]) == ("U shaped", 0.4, 2.0, 1.0)
    assert "FlatSupportLength" not in entry
    assert (entry["NormalStiffness"], entry["ShearStiffness"]) == (10000.0, 100.0)
    assert not any("geometry is not carried" in note for note in block["notes"])
    assert not any("stiffness is not carried" in note for note in block["notes"])


def test_referenced_types_without_geometry_keep_the_flat_default():
    equipment = Equipment.model_validate({
        "stinger": {"radius": 100.0, "sections": [{"length": 50.0}],
                    "rollers": [{"arc_length": 0.0, "support_type": "Roller A"}]},
        "support_types": [{"name": "Vee", "geometry": "V shaped", "diameter": 0.3,
                           "length": 1.5, "angle": 40.0}],
    })
    written = _build(equipment)
    assert written["Roller A"]["Geometry"] == "Flat"
    assert written["Roller A"]["FlatSupportLength"] == 10
    assert (written["Vee"]["NormalStiffness"], written["Vee"]["ShearStiffness"]) == (10e3, 100)
    assert (written["Vee"]["VSupportLength"], written["Vee"]["VSupportAngle"]) == (1.5, 40.0)


def test_a_geometry_may_redefine_a_default_name():
    written = _build(Equipment.model_validate({"support_types": [
        {"name": "Support type2", "geometry": "Flat", "diameter": 0.5, "flat_length": 3.0}]}))
    assert (written["Support type2"]["Diameter"],
            written["Support type2"]["FlatSupportLength"]) == (0.5, 3.0)
    assert list(written).count("Support type2") == 1


@pytest.mark.parametrize("bad, message", [
    ({"geometry": "U shaped", "diameter": 0.4, "horizontal_length": 2.0}, "vertical_length"),
    ({"geometry": "V shaped", "diameter": 0.4, "length": 1.0, "angle": 30.0,
      "flat_length": 1.0}, "flat_length"),
    ({"geometry": "Flat", "diameter": 0.4}, "flat_length"),
    ({"geometry": "Flat", "diameter": 0.0, "flat_length": 1.0}, "diameter"),
    ({"geometry": "V shaped", "diameter": 0.4, "length": 1.0, "angle": 180.0}, "angle"),
    ({"geometry": "Curved", "diameter": 0.4}, "geometry"),
    ({"geometry": "Flat", "diameter": float("nan"), "flat_length": 1.0}, "diameter"),
])
def test_bad_geometry_is_refused(bad, message):
    with pytest.raises(ValidationError, match=message):
        SupportTypeGeometry.model_validate({"name": "S", **bad})


def test_duplicate_support_type_names_are_refused():
    flat = {"name": "S", "geometry": "Flat", "diameter": 0.4, "flat_length": 1.0}
    with pytest.raises(ValidationError, match="unique"):
        Equipment.model_validate({"support_types": [flat, flat]})


FLAT = {"name": "S", "geometry": "Flat", "diameter": 0.4, "flat_length": 1.0}


@pytest.mark.parametrize("field", ["normal_stiffness", "shear_stiffness"])
@pytest.mark.parametrize("bad", [
    float("nan"), float("inf"), -1.0, True, np.bool_(True), "1000", "abc", 1 + 0j,
    np.ma.masked, datetime.timedelta(seconds=1), datetime.datetime(2027, 1, 1), [1000.0],
])
def test_bad_stiffness_is_refused(field, bad):
    with pytest.raises(ValidationError, match=field):
        SupportTypeGeometry.model_validate({**FLAT, field: bad})


def test_zero_normal_stiffness_is_refused_and_zero_shear_is_accepted():
    with pytest.raises(ValidationError, match="normal_stiffness"):
        SupportTypeGeometry.model_validate({**FLAT, "normal_stiffness": 0.0})
    zero = SupportTypeGeometry.model_validate({**FLAT, "shear_stiffness": 0.0})
    assert zero.shear_stiffness == 0.0


@pytest.mark.parametrize("value", [np.int32(1000), np.float64(0.1 * 3), 1000, 5e-324])
def test_numpy_and_edge_stiffness_is_accepted(value):
    entry = _build(Equipment.model_validate({"support_types": [
        {**FLAT, "normal_stiffness": value, "shear_stiffness": value}]}))["S"]
    assert entry["NormalStiffness"] == float(value)
    assert type(entry["NormalStiffness"]) is float
    assert entry["ShearStiffness"] == float(value)
