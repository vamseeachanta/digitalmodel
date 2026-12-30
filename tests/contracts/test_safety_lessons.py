"""Check incident sources and cautions returned by five Python calculations."""

import json
from collections import Counter
from dataclasses import asdict
from math import pi
from urllib.parse import urlsplit

import jsonschema
import pytest
import yaml

from digitalmodel.common.safety_cautions import CAUTIONS
from digitalmodel.marine_operations.towing import TowEquipment, check_towing_gear
from digitalmodel.marine_ops.installation.jtube_pull_in import (
    Declared,
    LineSection,
    Straight,
    check_bending,
    jtube_pull_in,
)
from digitalmodel.specialized.rigging.statics import calculate_two_leg_sling_forces
from digitalmodel.subsea.mooring_analysis.catenary import CatenaryAnalyzer
from digitalmodel.subsea.mooring_analysis.models import LineType, MooringLineProperties
from digitalmodel.subsea.pipeline.pipeline_pressure import PipeMaterial
from digitalmodel.subsea.pipeline.pipeline_pressure_workflow import api_internal_pressure_check
from digitalmodel.tug.towline import towline_load
from scripts.reusable.build_safety_cautions import DATA, build_cautions

OPERATIONS = {
    "mooring_catenary": "mooring",
    "sling_tension": "lifting",
    "towline_load": "towing",
    "jtube_pull_in": "pipelay",
    "pipe_burst": "pressure testing",
}


def test_lessons_are_sourced_and_match_the_shipped_cautions():
    assert build_cautions() == CAUTIONS
    lessons = json.loads((DATA / "lessons.json").read_text(encoding="utf-8"))
    publishers = yaml.safe_load((DATA / "sources.yml").read_text(encoding="utf-8"))["publishers"]
    counts = Counter(row["operation"] for row in lessons)
    for operation in {*OPERATIONS.values(), "hot work"}:
        assert counts[operation] >= 3
    assert set(CAUTIONS) == set(OPERATIONS)
    for row in lessons:
        assert publishers[urlsplit(row["source"]).netloc] == row["date_kind"]
        assert len(row["caution"].splitlines()) == 1
        assert "://" not in row["caution"]
    for tool, value in CAUTIONS.items():
        advice, source = value.splitlines()
        assert (OPERATIONS[tool], advice, source) in {
            (row["operation"], row["caution"], row["source"]) for row in lessons
        }


@pytest.mark.parametrize("field", ["id", "what_happened", "caution", "source"])
def test_schema_rejects_trailing_newline_in_unmapped_lesson(field):
    schema = json.loads((DATA / "schema.json").read_text(encoding="utf-8"))
    lessons = json.loads((DATA / "lessons.json").read_text(encoding="utf-8"))
    row = next(row for row in lessons if row["id"] == "osha-113093")
    row[field] += "\n"
    with pytest.raises(jsonschema.ValidationError, match="does not match"):
        jsonschema.validate(lessons, schema, format_checker=jsonschema.FormatChecker())


def test_mooring_catenary():
    # The 60-degree fairlead example in mcp_ported_functions.yaml.
    line = MooringLineProperties(
        line_type=LineType.CHAIN, length=500, diameter=1, mbl=1, weight_water=1000, ea=1
    )
    result = asdict(CatenaryAnalyzer(100).solve_catenary(line, 981, 100))
    assert result["horizontal_distance"] == pytest.approx(131.69578969248167)
    assert result["caution"] == CAUTIONS["mooring_catenary"]


def test_sling_tension():
    result = asdict(calculate_two_leg_sling_forces(100, 0))
    assert result["tension_per_leg"] == 50
    assert result["caution"] == CAUTIONS["sling_tension"]


@pytest.mark.parametrize("capacity, expected", [(200_000, True), (199_999, False)])
def test_towline_load(capacity, expected):
    # Benign area and ABS both require twice the bollard pull, in N and tf respectively.
    gear = check_towing_gear(TowEquipment(100_000, 1, capacity, 250_000), benign_area=True)
    assert gear.required_mbl_n == 200_000
    assert gear.towline_ok is expected
    assert gear.bridle_ok is True
    load = towline_load(100, society="ABS", selected_mbl_t=capacity / 1000)
    assert load.required_mbl_t == 200
    assert load.adequate is expected
    assert asdict(gear)["caution"] == asdict(load)["caution"] == CAUTIONS["towline_load"]


def _vertical_pull():
    return jtube_pull_in(
        [Straight(10, pi / 2)],
        [LineSection("wire", 10, 1)],
        friction=Declared(0, "frictionless"),
        back_tension_kn=Declared(5, "test input"),
        radial_clearance_m=Declared(0, "centred"),
    )


def test_jtube_pull_in():
    result = _vertical_pull()
    assert result["top_tension_kn"] == 15  # 5 kN back tension plus 10 kN weight
    assert result["caution"] == CAUTIONS["jtube_pull_in"]


def test_unmapped_check_does_not_inherit_a_caution():
    result = check_bending(_vertical_pull(), Declared(100, "test input"))
    assert result["status"] == "not_evaluated"
    assert "caution" not in result


@pytest.mark.parametrize("pressure, expected", [(25, True), (26, False)])
def test_pipe_burst(pressure, expected):
    # X65 example in mcp_ported_functions.yaml, on both sides of the design limit.
    result = api_internal_pressure_check(
        pressure, 0, 0.32385, 0.0127, PipeMaterial("X65", 448.16, 530.9), 0.9, "design"
    )
    assert result["p_b"] == pytest.approx(35.96546938775511)
    assert result["p_allowable"] == pytest.approx(25.89513795918368)
    assert result["pass"] is expected
    assert result["caution"] == CAUTIONS["pipe_burst"]
