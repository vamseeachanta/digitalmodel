"""Typed mooring with generic host objects (digitalmodel #3972).

A typed ``mooring`` section names the vessel its fairleads connect to, but the
mooring schema has no place to define that vessel.  These tests check that a
``generic`` section may carry the host objects next to ``mooring``, that the
example specification generates and passes post-validation, and that the
emitted includes match the committed golden. Only the solver test needs a licence.
"""

from __future__ import annotations

import copy
import itertools
import math
import re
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


@pytest.mark.solver
@pytest.mark.parametrize("spread", ["load_offset_spread", "mooring_spread_catenary"])
def test_native_spread_load_and_statics(spread, tmp_path):
    """Load both generated masters and require a solved tension at each End B."""
    source = EXAMPLE.parents[1] / spread / "spec.yml"
    ModularModelGenerator(source).generate(tmp_path)
    include = tmp_path / "includes/20_generic_objects.yml"
    objects = yaml.safe_load(include.read_text(encoding="utf-8"))
    names = [line["Name"] for line in objects["Lines"]]
    assert names == ["Leg1", "Leg2", "Leg3", "Leg4"]

    api = pytest.importorskip("OrcFxAPI")
    model = api.Model()
    model.LoadData(str(tmp_path / "master.yml"))
    chain = model["chain_76mm_R4"]
    assert chain.MassPerUnitLength == pytest.approx(0.1149424)
    assert chain.OD == pytest.approx(0.1368)
    model.CalculateStatics()
    for name in names:
        tension = model[name].StaticResult("Effective Tension", api.oeEndB)
        assert math.isfinite(tension) and tension > 0, (name, tension)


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
def test_invalid_in_place_host_position_raises_validation_error(
    example, tmp_path, method
):
    spec = ProjectInputSpec(**example)
    generator = ModularModelGenerator.from_spec(spec)
    spec.generic.vessels[0].initial_position[0] = "invalid"
    output = tmp_path / "out"
    with pytest.raises(ValidationError, match="initial_position"):
        getattr(generator, method)(output)
    assert not output.exists()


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
    del example["generic"]
    output = tmp_path / "out"
    with pytest.raises(ModelValidationError, match="Winch_Leg1.*FPSO"):
        _generate(example, output)
    assert not output.exists()


def test_winch_cannot_attach_to_a_line_type(example, tmp_path):
    for leg in example["mooring"]["lines"]:
        leg["fairlead"]["vessel"] = "chain_76mm_R4"
    with pytest.raises(ValueError, match="chain_76mm_R4"):
        _generate(example, tmp_path / "out")


@pytest.mark.parametrize("with_hosts", [False, True], ids=["alone", "with-generic"])
@pytest.mark.parametrize(
    ("domain", "source"),
    [
        ("pipeline", "library/templates/pipeline_installation"),
        ("riser", "library/templates/riser_catenary"),
        # FOWT replaces the generic model, silently dropping mooring legs and host objects.
        ("fowt", "examples/fowt/oc4-deepcwind"),
    ],
    ids=["pipeline", "riser", "fowt"],
)
def test_mooring_rejects_other_domains(example, domain, source, with_hosts):
    if not with_hosts:
        del example["generic"]
    path = REPO / "docs/domains/orcaflex" / source / "spec.yml"
    example[domain] = yaml.safe_load(path.read_text(encoding="utf-8"))[domain]
    with pytest.raises(ValidationError, match="multiple model types"):
        ProjectInputSpec(**example)


# Root-validator order of the domain sections, as listed in its diagnostic.
DOMAINS = ("pipeline", "riser", "mooring", "generic", "fowt")
# Multi-domain combinations the root validator accepts: the riser fallback
# and the mooring host objects.  Any other pair, triple or larger set fails.
ACCEPTED_PAIRS = ({"riser", "generic"}, {"mooring", "generic"})
TEMPLATES = REPO / "docs/domains/orcaflex/library/templates"


def _section(template: str, key: str) -> dict:
    data = yaml.safe_load((TEMPLATES / template / "spec.yml").read_text(encoding="utf-8"))
    return data[key]


@pytest.fixture(scope="module")
def domain_sections() -> dict:
    example = yaml.safe_load(EXAMPLE.read_text(encoding="utf-8"))
    fowt_spec = REPO / "docs/domains/orcaflex/examples/fowt/oc4-deepcwind/spec.yml"
    fowt = yaml.safe_load(fowt_spec.read_text(encoding="utf-8"))
    return {
        "pipeline": _section("pipeline_installation", "pipeline"),
        "riser": _section("riser_catenary", "riser"),
        "mooring": example["mooring"],
        "generic": example["generic"],
        "fowt": fowt["fowt"],
    }


@pytest.mark.parametrize(
    "subset",
    [
        combo
        for size in range(len(DOMAINS) + 1)
        for combo in itertools.combinations(DOMAINS, size)
    ],
    ids=lambda combo: "+".join(combo) or "none",
)
def test_domain_combination_truth_table(example, domain_sections, subset):
    """Every subset of the five domain sections against the root validator."""
    data = {key: example[key] for key in ("metadata", "environment")}
    data.update({key: copy.deepcopy(domain_sections[key]) for key in subset})
    if not subset:
        with pytest.raises(ValidationError, match="must be defined in spec"):
            ProjectInputSpec(**data)
    elif len(subset) == 1 or set(subset) in ACCEPTED_PAIRS:
        spec = ProjectInputSpec(**data)
        assert {key for key in DOMAINS if getattr(spec, key) is not None} == set(subset)
    else:
        listed = re.escape(f"({', '.join(subset)})")
        with pytest.raises(
            ValidationError, match=f"Cannot define multiple model types {listed}"
        ):
            ProjectInputSpec(**data)


@pytest.mark.parametrize(
    ("section", "user_object", "collection"),
    [
        ("line_types", {"name": "chain_76mm_R4"}, "LineTypes"),
        ("lines", {"name": "Leg1"}, "Lines"),
        ("winches", {"name": "Winch_Leg1"}, "Winches"),
        # Native object names are case-insensitive across collections.
        ("buoys_6d", {"name": "LEG1", "connection": "Free"}, "6DBuoys"),
    ],
)
def test_host_object_named_like_router_object_is_rejected(
    example, tmp_path, section, user_object, collection
):
    """A generic object that reuses a router-generated name is not merged twice.

    The mooring router output is appended to the host collections, so a clash
    is reported as a duplicate name rather than emitted as two objects.
    """
    example["generic"][section] = [user_object]
    output = tmp_path / "out"
    with pytest.raises(ModelValidationError) as error:
        _generate(example, output)
    duplicates = [
        finding
        for finding in error.value.findings
        if finding.level == "error" and finding.category == "duplicate"
    ]
    assert [finding.object_name.casefold() for finding in duplicates] == [
        user_object["name"].casefold()
    ]
    assert f"20_generic_objects.yml:{collection}" in duplicates[0].message
    assert not output.exists()


def test_example_generates_host_vessel_lines_and_winches(example, tmp_path):
    includes = _generate(example, tmp_path / "out")
    objects = yaml.safe_load((includes / "20_generic_objects.yml").read_text(encoding="utf-8"))
    sections = list(objects)
    assert sections.index("VesselTypes") < sections.index("Vessels") < sections.index("Winches")
    (vessel_type,) = objects["VesselTypes"]
    (host_vessel,) = objects["Vessels"]
    assert host_vessel["Name"] == "FPSO"
    assert host_vessel["VesselType"] == vessel_type["Name"] == "FPSO Type"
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
        mass = 19.9 * diameter**2  # Orcina Chain table: studless, te/m.
        displaced = example["environment"]["water"]["density"] * math.pi * (1.8 * diameter)**2 / 4
        weight = (mass - displaced) * 9.80665  # kN/m; studless OD = 1.8d.
        fx, fy, fz = line["line_end_position"]
        ax, ay, az = line["anchor"]["position"]
        height = fz - az
        assert height == pytest.approx(190.0)
        horizontal_tension = line["pretension"] - weight * height
        a = horizontal_tension / weight
        suspended = math.sqrt(height**2 + 2 * height * a)
        grounded = segment["length"] - suspended
        span = grounded + a * math.asinh(suspended / a)
        assert horizontal_tension == pytest.approx(313.90, abs=0.1)
        assert suspended == pytest.approx(397.35, abs=0.1)
        assert grounded == pytest.approx(502.65, abs=0.1)
        assert span == pytest.approx(836.35, abs=0.1)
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
    2026-11-12; the example header gives the source URLs and assumptions.
    Breaking load is a source comparator, not a factored design allowable.
    """
    includes = _generate(example, tmp_path / "out")
    objects = yaml.safe_load((includes / "20_generic_objects.yml").read_text(encoding="utf-8"))
    segment = example["mooring"]["lines"][0]["segments"][0]
    assert segment["grade"] == "R4"
    d = segment["diameter"]  # Source equations use metres, tonnes and kN.
    (lt,) = objects["LineTypes"]
    assert lt["MassPerUnitLength"] == pytest.approx(19.9 * d**2)  # Studless.
    assert lt["EA"] == pytest.approx(0.854e8 * d**2)  # Studless.
    assert lt["AllowableTension"] == pytest.approx(2.74e4 * d**2 * (44 - 80 * d))
    assert lt["OD"] == pytest.approx(1.8 * d)
    assert lt["Cd"] == [2.4, None, 1.15]
    assert lt["Ca"] == [1, None, 0.5]
    normal_diameter, axial_diameter = _drag_diameters(lt)
    assert normal_diameter == pytest.approx(d)
    assert axial_diameter == pytest.approx(d / math.pi)


def test_example_matches_golden(example, tmp_path):
    includes = _generate(example, tmp_path / "out")
    golden_files = sorted(p.name for p in GOLDEN.glob("*.yml"))
    assert golden_files == sorted(p.name for p in includes.glob("*.yml"))
    for name in golden_files:
        got = yaml.safe_load((includes / name).read_text(encoding="utf-8"))
        want = yaml.safe_load((GOLDEN / name).read_text(encoding="utf-8"))
        assert got == want, name


def test_anchor_above_bed_requires_explicit_fixed_endpoint(example):
    anchor = example["mooring"]["lines"][1]["anchor"]
    anchor["position"][2] = -199.9
    with pytest.raises(ValidationError, match=r"Leg2.*-199.9.*seabed.*-200"):
        ProjectInputSpec(**example)
    anchor["type"] = "fixed"
    assert ProjectInputSpec(**example).mooring.lines[1].anchor.position[2] == -199.9


def test_anchor_uses_local_bed_elevation(example):
    # Orcina, Environment / Seabed data. Rise 1 m per 10 m along global Y.
    example["environment"]["raw_properties"] = {
        "WaterSurfaceZ": 5, "SeabedOrigin": [10, 20], "SeabedSlopeDirection": 90,
    }
    example["environment"]["seabed"]["slope"] = math.degrees(math.atan(0.1))
    for leg in example["mooring"]["lines"]:
        leg["anchor"]["position"] = [100, 70, -190]  # 5 - 200 + (70 - 20)/10
    ProjectInputSpec(**example)
    example["mooring"]["lines"][0]["anchor"]["position"][1] = -30
    with pytest.raises(ValidationError, match=r"Leg1.*seabed.*-200"):
        ProjectInputSpec(**example)


@pytest.mark.parametrize("z", [math.nan, -math.inf])
def test_invalid_anchor_elevation_is_refused(example, z):
    example["mooring"]["lines"][0]["anchor"]["position"][2] = z
    with pytest.raises(ValidationError, match="finite"):
        ProjectInputSpec(**example)


def test_profile_requires_local_bathymetry(example):
    example["environment"]["raw_properties"] = {"SeabedType": "Profile"}
    example["mooring"]["lines"][0]["anchor"]["position"][2] = -150
    with pytest.warns(UserWarning, match="local bathymetry"):
        ProjectInputSpec(**example)


def test_raised_surface_datum_accepts_anchor_on_level_bed(example):
    # Surface +105 m, depth 100 m, level bed: bed z = 105 - 100 = +5 m.
    example["environment"]["raw_properties"] = {"WaterSurfaceZ": 105}
    example["environment"]["water"]["depth"] = 100
    example["environment"]["seabed"]["slope"] = 0
    for leg in example["mooring"]["lines"]:
        leg["anchor"]["position"][2] = 5
    spec = ProjectInputSpec(**example)
    assert all(leg.anchor.position[2] == 5 for leg in spec.mooring.lines)
    example["mooring"]["lines"][0]["anchor"]["position"][2] = 5.1
    with pytest.raises(ValidationError, match=r"Leg1.*5.1.*seabed.*z=5 m"):
        ProjectInputSpec(**example)


def test_lowered_surface_datum_refuses_anchor_above_water_on_profile(example):
    # Surface -10 m: z = -5 m is 5 m above the water, whatever the bathymetry.
    example["environment"]["raw_properties"] = {
        "WaterSurfaceZ": -10, "SeabedType": "Profile",
    }
    example["mooring"]["lines"][0]["anchor"]["position"][2] = -5
    with pytest.raises(ValidationError, match=r"Leg1.*-5.*water surface z=-10"):
        ProjectInputSpec(**example)
    example["mooring"]["lines"][0]["anchor"]["position"][2] = -10
    with pytest.raises(ValidationError, match=r"Leg1.*water surface"):
        ProjectInputSpec(**example)


def test_anchor_exactly_at_surface_is_refused(example):
    """z = 0 is the boundary: the mean water level is not a mooring anchor (#3988)."""
    example["mooring"]["lines"][0]["anchor"]["position"][2] = 0.0
    with pytest.raises(ValidationError, match="at or above the water surface"):
        ProjectInputSpec(**example)
