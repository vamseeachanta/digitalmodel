"""Typed mooring with generic host objects (digitalmodel #3972).

A typed ``mooring`` section names the vessel its fairleads connect to, but the
mooring schema has no place to define that vessel.  These tests check that a
``generic`` section may carry the host objects next to ``mooring``, that the
example specification generates and passes post-validation, and that the
emitted includes match the committed golden.  No OrcaFlex licence is used.
"""

from __future__ import annotations

import copy
import math
from pathlib import Path

import pytest
import yaml
from pydantic import ValidationError

from digitalmodel.solvers.orcaflex.modular_generator import (
    ModelValidationError,
    ModularModelGenerator,
)
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec
from digitalmodel.solvers.orcaflex.modular_generator.schema.generic import (
    GenericBuoy3D,
    GenericBuoy6D,
    GenericModel,
    GenericVessel,
)

REPO = Path(__file__).resolve().parents[4]
EXAMPLE = REPO / "docs/domains/orcaflex/examples/modular/typed/mooring_spread_catenary/spec.yml"
GOLDEN = Path(__file__).parent / "goldens/typed/mooring_spread_catenary"


@pytest.fixture
def example() -> dict:
    return yaml.safe_load(EXAMPLE.read_text(encoding="utf-8"))


def _generate(data: dict, out: Path) -> Path:
    ModularModelGenerator.from_spec(ProjectInputSpec(**data)).generate(out)
    return out / "includes"


def test_mooring_with_generic_host_is_accepted(example):
    spec = ProjectInputSpec(**example)
    assert spec.is_mooring() and spec.is_generic()
    assert [v.name for v in spec.generic.vessels] == ["FPSO"]


def test_host_merge_preserves_omitted_and_explicit_null_fields(example, tmp_path):
    example["generic"]["buoys_3d"] = [
        {"name": "PropertyMass", "properties": {"Mass": 12}},
        {"name": "ExplicitNull", "properties": {"Mass": 12}, "mass": None},
    ]
    includes = _generate(example, tmp_path / "out")
    objects = yaml.safe_load((includes / "20_generic_objects.yml").read_text(encoding="utf-8"))
    masses = {buoy["Name"]: buoy["Mass"] for buoy in objects["3DBuoys"]}
    assert masses == {"PropertyMass": 12, "ExplicitNull": None}


@pytest.mark.parametrize("method", ["generate", "generate_with_overrides"])
def test_repeat_generation_from_original_host(example, tmp_path, method):
    generator = ModularModelGenerator.from_spec(ProjectInputSpec(**example))
    generate = getattr(generator, method)
    first, second = tmp_path / "first", tmp_path / "second"
    generate(first)
    generate(second)
    include = Path("includes/20_generic_objects.yml")
    assert (first / include).read_bytes() == (second / include).read_bytes()


def test_mooring_without_host_still_fails_post_validation(example, tmp_path):
    data = copy.deepcopy(example)
    del data["generic"]
    with pytest.raises(Exception, match="FPSO"):
        _generate(data, tmp_path / "out")


@pytest.mark.parametrize("pretensioned", [True, False])
def test_mooring_cannot_attach_to_a_line_type(example, tmp_path, pretensioned):
    for leg in example["mooring"]["lines"]:
        leg["fairlead"]["vessel"] = "chain_76mm_R4"
        if not pretensioned:
            leg.pop("pretension")
    output = tmp_path / "out"
    with pytest.raises(ModelValidationError) as error:
        _generate(example, output)
    findings = [finding for finding in error.value.findings if finding.level == "error"]
    assert {finding.object_name for finding in findings} == {
        ("Winch_" if pretensioned else "") + leg["name"]
        for leg in example["mooring"]["lines"]
    }
    assert len(findings) == 4
    assert all("chain_76mm_R4" in finding.message for finding in findings)
    if not pretensioned:
        assert all("End B" in finding.message for finding in findings)
    assert not output.exists()


TEMPLATES = REPO / "docs/domains/orcaflex/library/templates"


def _section(template: str, key: str) -> dict:
    data = yaml.safe_load((TEMPLATES / template / "spec.yml").read_text(encoding="utf-8"))
    return data[key]


@pytest.mark.parametrize(
    ("template", "key"),
    [("pipeline_installation", "pipeline"), ("riser_catenary", "riser")],
)
def test_other_domain_combinations_still_rejected(example, template, key):
    data = copy.deepcopy(example)
    data[key] = _section(template, key)
    with pytest.raises(ValidationError, match="multiple model types"):
        ProjectInputSpec(**data)


def test_mooring_generic_and_fowt_rejected(example):
    # The FOWT router replaces the generic model, which would drop the
    # mooring legs and their host objects without an error.
    fowt = yaml.safe_load(
        (REPO / "docs/domains/orcaflex/examples/fowt/oc4-deepcwind/spec.yml")
        .read_text(encoding="utf-8")
    )
    data = copy.deepcopy(example)
    data["fowt"] = fowt["fowt"]
    with pytest.raises(ValidationError, match="multiple model types"):
        ProjectInputSpec(**data)


def test_mooring_and_riser_without_generic_rejected(example):
    data = copy.deepcopy(example)
    del data["generic"]
    data["riser"] = _section("riser_catenary", "riser")
    with pytest.raises(ValidationError, match="multiple model types"):
        ProjectInputSpec(**data)


def test_example_generates_host_vessel_lines_and_winches(example, tmp_path):
    includes = _generate(example, tmp_path / "out")
    objects = yaml.safe_load((includes / "20_generic_objects.yml").read_text(encoding="utf-8"))
    assert [v["Name"] for v in objects["Vessels"]] == ["FPSO"]
    lines = {line["Name"]: line for line in objects["Lines"]}
    assert sorted(lines) == ["Leg1", "Leg2", "Leg3", "Leg4"]
    winches = {w["Name"]: w for w in objects["Winches"]}
    assert sorted(winches) == ["Winch_Leg1", "Winch_Leg2", "Winch_Leg3", "Winch_Leg4"]
    for leg in example["mooring"]["lines"]:
        line = lines[leg["name"]]
        assert line["EndAConnection"] == "Fixed" and line["EndAZ"] == -200
        assert line["EndBConnection"] == "Free"
        end_b = [line["EndB" + axis] for axis in "XYZ"]
        assert end_b == leg["line_end_position"]
        host, end = winches["Winch_" + leg["name"]][
            "Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionzRelativeTo"
        ]
        assert host == ["FPSO", *leg["fairlead"]["position"]]
        assert end == [line["Name"], 0, 0, 0, "End B"]
        # The example host starts at the global origin with zero heading.
        assert math.dist(host[1:], end_b) == pytest.approx(10.0, abs=0.01)


def test_winch_applies_specified_tension_in_statics_and_each_stage(example, tmp_path):
    example["simulation"] = {"stages": [5, 10, 15]}
    includes = _generate(example, tmp_path / "out")
    objects = yaml.safe_load((includes / "20_generic_objects.yml").read_text(encoding="utf-8"))
    for winch in objects["Winches"]:
        assert winch["WinchControlType"] == "By stage"
        assert winch["StageMode, StageValue"] == [["Specified tension", 500]] * 4
        assert "WinchControl" not in winch and "Tension" not in winch


def test_winch_rows_follow_general_property_stage_override(example, tmp_path):
    # Simulation keeps its default two stages; the generic override has three.
    example["generic"]["general_properties"] = {"StageDuration": [5, 10, 15]}
    includes = _generate(example, tmp_path / "out")
    objects = yaml.safe_load((includes / "20_generic_objects.yml").read_text(encoding="utf-8"))
    assert objects["General"]["StageDuration"] == [5, 10, 15]
    for winch in objects["Winches"]:
        # One statics row plus one row per stage in the effective StageDuration.
        assert winch["StageMode, StageValue"] == [["Specified tension", 500]] * 4


@pytest.mark.parametrize("method", ["generate", "generate_with_overrides"])
@pytest.mark.parametrize("initial_override", [False, True])
def test_repeat_winch_rows_follow_current_host_stages(
    example, tmp_path, method, initial_override
):
    example["simulation"] = {"stages": [5, 10]}
    host_data = example["generic"]
    host_data["general_properties"] = (
        {"StageDuration": [5, 10]} if initial_override else {}
    )
    spec = ProjectInputSpec(**example)
    generator = ModularModelGenerator.from_spec(spec)
    host_stages = spec.generic.general_properties
    for run, stages in (("first", [5, 10]), ("second", [5, 10, 15]), ("third", [20])):
        if run != "first":
            host_stages["StageDuration"] = list(stages)
        output = tmp_path / run
        getattr(generator, method)(output)
        fresh = ModularModelGenerator.from_spec(spec)
        fresh_output = tmp_path / (run + "_fresh")
        getattr(fresh, method)(fresh_output)
        include = "includes/20_generic_objects.yml"
        objects = yaml.safe_load((output / include).read_text(encoding="utf-8"))
        fresh_objects = yaml.safe_load((fresh_output / include).read_text(encoding="utf-8"))
        if run != "first" or initial_override:
            assert objects["General"]["StageDuration"] == stages
        assert objects == fresh_objects
        for winch in objects["Winches"]:
            assert winch["StageMode, StageValue"] == [
                ["Specified tension", 500]
            ] * (len(stages) + 1)


@pytest.mark.parametrize(
    ("section", "collection"),
    [("buoys_6d", "6DBuoys"), ("buoys_3d", "3DBuoys")],
)
def test_pretensioned_mooring_generates_with_buoy_host(
    example, tmp_path, section, collection
):
    data = copy.deepcopy(example)
    data["generic"] = {section: [{"name": "BuoyHost", "connection": "Free"}]}
    for line in data["mooring"]["lines"]:
        # Object lookup is case-insensitive, as it is for vessel hosts.
        line["fairlead"]["vessel"] = "buoyhost"
    includes = _generate(data, tmp_path / "out")
    objects = yaml.safe_load((includes / "20_generic_objects.yml").read_text(encoding="utf-8"))
    assert [buoy["Name"] for buoy in objects[collection]] == ["BuoyHost"]
    assert len(objects["Lines"]) == len(objects["Winches"]) == 4
    assert all(line["EndBConnection"] == "Free" for line in objects["Lines"])
    assert all(
        winch["Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionzRelativeTo"][0][0]
        == "buoyhost"
        for winch in objects["Winches"]
    )


@pytest.mark.parametrize(
    ("section", "collection"),
    [("buoys_6d", "6DBuoys"), ("buoys_3d", "3DBuoys")],
)
def test_direct_mooring_declares_buoy_before_lines(
    example, tmp_path, section, collection
):
    example["generic"] = {section: [{"name": "BuoyHost", "connection": "Free"}]}
    for leg in example["mooring"]["lines"]:
        leg.pop("pretension")
        leg["fairlead"]["vessel"] = "BuoyHost"
    includes = _generate(example, tmp_path / "out")
    objects = yaml.safe_load((includes / "20_generic_objects.yml").read_text(encoding="utf-8"))
    assert list(objects).index(collection) < list(objects).index("Lines")
    assert "Winches" not in objects
    for line, leg in zip(objects["Lines"], example["mooring"]["lines"]):
        assert line["EndBConnection"] == "BuoyHost"
        assert [line["EndB" + axis] for axis in "XYZ"] == leg["fairlead"]["position"]


def test_direct_mooring_missing_host_fails_post_validation(example, tmp_path):
    del example["generic"]
    for leg in example["mooring"]["lines"]:
        leg.pop("pretension")
    output = tmp_path / "out"
    with pytest.raises(ModelValidationError) as error:
        _generate(example, output)
    findings = [finding for finding in error.value.findings if finding.level == "error"]
    assert len(findings) == 4
    assert all("End B" in finding.message and "FPSO" in finding.message for finding in findings)
    assert not output.exists()


@pytest.mark.parametrize(
    ("field", "section", "object_type"),
    [
        ("vessels", "Vessels", GenericVessel),
        ("buoys_6d", "6DBuoys", GenericBuoy6D),
        ("buoys_3d", "3DBuoys", GenericBuoy3D),
    ],
)
def test_in_place_host_collection_additions_survive_from_spec(
    example, tmp_path, field, section, object_type
):
    spec = ProjectInputSpec(**example)
    spec.generic = GenericModel()
    # Appending does not mark the collection as explicitly set in Pydantic.
    getattr(spec.generic, field).append(object_type(name="FPSO", connection="Free"))
    assert field not in spec.generic.model_fields_set
    generator = ModularModelGenerator.from_spec(spec)
    for run in ("first", "second"):
        output = tmp_path / run
        generator.generate(output)
        objects = yaml.safe_load(
            (output / "includes/20_generic_objects.yml").read_text(encoding="utf-8")
        )
        assert objects[section] == [{"Name": "FPSO", "Connection": "Free"}]
        assert len(objects["Lines"]) == len(objects["Winches"]) == 4
    assert field not in spec.generic.model_fields_set


@pytest.mark.parametrize("method", ["generate", "generate_with_overrides"])
@pytest.mark.parametrize(
    ("field", "section", "object_type"),
    [
        ("vessels", "Vessels", GenericVessel),
        ("buoys_6d", "6DBuoys", GenericBuoy6D),
        ("buoys_3d", "3DBuoys", GenericBuoy3D),
    ],
)
def test_in_place_host_properties_survive_from_spec(
    example, tmp_path, method, field, section, object_type
):
    spec = ProjectInputSpec(**example)
    spec.generic = GenericModel()
    host = object_type(name="FPSO", connection="Free")
    getattr(spec.generic, field).append(host)
    generator = ModularModelGenerator.from_spec(spec)
    for run, position in (("first", [1, 2, 3]), ("second", [4, 5, 6])):
        host.properties["InitialPosition"] = position
        original = spec.model_dump()
        output = tmp_path / run
        getattr(generator, method)(output)
        objects = yaml.safe_load(
            (output / "includes/20_generic_objects.yml").read_text(encoding="utf-8")
        )
        assert objects[section] == [
            {"Name": "FPSO", "Connection": "Free", "InitialPosition": position}
        ]
        assert len(objects["Lines"]) == len(objects["Winches"]) == 4
        assert spec.model_dump() == original
        assert field not in spec.generic.model_fields_set
        assert "properties" not in host.model_fields_set


@pytest.mark.parametrize("position", ["omitted", None])
def test_pretension_requires_line_end_position_at_input_boundary(example, position):
    leg = example["mooring"]["lines"][0]
    if position == "omitted":
        leg.pop("line_end_position")
    else:
        leg["line_end_position"] = position
    with pytest.raises(ValidationError, match="Leg1.*pretension.*line_end_position"):
        ProjectInputSpec(**example)


def test_direct_mooring_does_not_require_line_end_position(example):
    for leg in example["mooring"]["lines"]:
        leg.pop("pretension")
        leg.pop("line_end_position")
    spec = ProjectInputSpec(**example)
    assert all(leg.line_end_position is None for leg in spec.mooring.lines)


def test_example_anchor_radius_matches_hand_catenary(example):
    """Anchor placement in the example follows the inextensible catenary.

    Independently derive the comparator from the illustrative mass and
    displacement assumptions, rather than copying a router/golden result.
    This establishes arithmetic consistency, not chain-property qualification.
    """
    for line in example["mooring"]["lines"]:
        segment = line["segments"][0]
        diameter = segment["diameter"]
        mass = 21.9 * diameter**2  # Orcina Chain table: studlink, te/m.
        displaced = example["environment"]["water"]["density"] * math.pi * diameter**2
        weight = (mass - displaced) * 9.80665  # kN/m; assumed OD = 2d.
        fx, fy, fz = line["line_end_position"]
        ax, ay, az = line["anchor"]["position"]
        height = fz - az
        assert height == pytest.approx(190.0)
        horizontal_tension = line["pretension"] - weight * height
        a = horizontal_tension / weight
        suspended = math.sqrt(height**2 + 2 * height * a)
        grounded = segment["length"] - suspended
        span = grounded + a * math.asinh(suspended / a)
        assert horizontal_tension == pytest.approx(299.0, abs=0.1)
        assert suspended == pytest.approx(378.8, abs=0.1)
        assert grounded == pytest.approx(521.2, abs=0.1)
        assert span == pytest.approx(832.9, abs=0.1)
        assert math.hypot(ax - fx, ay - fy) == pytest.approx(span, abs=0.5)
        # Resolve the wire force at free End B into catenary H and w*s.
        hx, hy, hz = line["fairlead"]["position"]
        wire = math.dist([hx, hy, hz], [fx, fy, fz])
        force_per_m = line["pretension"] / wire
        radius = math.hypot(ax - fx, ay - fy)
        assert (hx - fx) * force_per_m == pytest.approx(horizontal_tension * (fx - ax) / radius, abs=0.1)
        assert (hy - fy) * force_per_m == pytest.approx(horizontal_tension * (fy - ay) / radius, abs=0.1)
        assert (hz - fz) * force_per_m == pytest.approx(weight * suspended, abs=0.1)


def _drag_diameters(line_type):
    return tuple(
        line_type[key] if line_type.get(key) is not None else line_type["OD"]
        for key in ("NormalDragLiftDiameter", "AxialDragLiftDiameter")
    )


def test_explicit_drag_diameters_override_od_in_hand_check():
    line_type = {"OD": 0.152, "NormalDragLiftDiameter": 0.076, "AxialDragLiftDiameter": 0.024}
    assert _drag_diameters(line_type) == (0.076, 0.024)


def test_example_property_basis_is_independent_of_serialization(example, tmp_path):
    """Compare generated quantities with the cited public preliminary relations.

    Source: Orcina webhelp, Chain and Chain: Mechanical properties, accessed
    2026-11-12; the example header gives the source URLs and discrepancies.
    Breaking load is a source comparator, not a factored design allowable.
    """
    includes = _generate(example, tmp_path / "out")
    objects = yaml.safe_load((includes / "20_generic_objects.yml").read_text(encoding="utf-8"))
    segment = example["mooring"]["lines"][0]["segments"][0]
    assert segment["grade"] == "R4"
    d = segment["diameter"]  # Source equations use metres, tonnes and kN.
    (lt,) = objects["LineTypes"]
    assert lt["MassPerUnitLength"] == pytest.approx(21.9 * d**2)  # Studlink.
    assert lt["EA"] == pytest.approx(0.854e8 * d**2)  # Studless.
    assert lt["AllowableTension"] == pytest.approx(2.74e4 * d**2 * (44 - 80 * d))
    # Pin the documented disagreements; these are generation assumptions.
    assert lt["OD"] == pytest.approx(2 * d)
    assert lt["OD"] != pytest.approx(1.8 * d)  # Public studless equivalent OD.
    assert lt["MassPerUnitLength"] != pytest.approx(19.9 * d**2)  # Studless.
    assert lt["Cd"] == [2.4, None, 0.008]
    normal_diameter, axial_diameter = _drag_diameters(lt)
    assert normal_diameter != pytest.approx(d)
    assert axial_diameter != pytest.approx(d / math.pi)


def test_example_matches_golden(example, tmp_path):
    includes = _generate(example, tmp_path / "out")
    golden_files = sorted(p.name for p in GOLDEN.glob("*.yml"))
    assert golden_files == sorted(p.name for p in includes.glob("*.yml"))
    for name in golden_files:
        got = yaml.safe_load((includes / name).read_text(encoding="utf-8"))
        want = yaml.safe_load((GOLDEN / name).read_text(encoding="utf-8"))
        assert got == want, name
