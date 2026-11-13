"""Typed top tensioners for top-tensioned and drilling risers (#3976).

The typed riser had no tensioner, so a top-tensioned riser existed only as a
generic pass-through. ``riser.tensioners`` now emits linear spring/damper
links from the vessel to the free riser top, with unstretched lengths that
give the target vertical tension in the generated geometry. Native data names
are compared with the public examples "H03 Floating and stowed lines" (linear
spring/damper) and "B01 Drilling riser". No OrcaFlex licence is used.
"""

from __future__ import annotations

import copy
import math
from pathlib import Path

import pytest
import yaml
from pydantic import ValidationError

from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.builders.context import BuilderContext
from digitalmodel.solvers.orcaflex.modular_generator.builders.riser_links_builder import (
    RiserLinksBuilder,
)
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

REPO = Path(__file__).resolve().parents[4]
EXAMPLE = REPO / "docs/domains/orcaflex/examples/modular/typed/riser_top_tensioned/spec.yml"
NATIVE_LINKS = REPO / (
    "docs/domains/orcaflex/examples/modular/H03/H03 Floating and stowed lines/includes/11_links.yml"
)
GOLDEN = Path(__file__).parent / "goldens/typed/riser_top_tensioned"
CONN = "Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionzRelativeTo"


@pytest.fixture
def example() -> dict:
    return yaml.safe_load(EXAMPLE.read_text(encoding="utf-8"))


def _links(data: dict) -> list[dict]:
    spec = ProjectInputSpec(**data)
    return RiserLinksBuilder(spec, BuilderContext()).build()["Links"]


def test_tensioner_links_geometry_and_unstretched_length(example):
    links = _links(example)
    assert [link["Name"] for link in links] == [f"Tensioner_{i}" for i in range(1, 5)]
    for i, link in enumerate(links):
        vessel_end, riser_end = link[CONN]
        angle = math.radians(45 + 90 * i)
        assert vessel_end[0] == "TLP"
        assert vessel_end[1] == pytest.approx(3 * math.cos(angle), abs=1e-6)
        assert vessel_end[2] == pytest.approx(3 * math.sin(angle), abs=1e-6)
        assert vessel_end[3] == 20
        assert riser_end == ["TTR", 0, 0, 0, "End A"]
        # Hand value in the example header: L0 = 8.544 - 267.0 / 50 = 3.204 m.
        assert link["UnstretchedLength"] == pytest.approx(3.204, abs=0.001)
        assert link["Stiffness"] == 50
        # Zero damping is a linear damper with constant 0, as in the native
        # H03 linear link; LinearDamper No selects a velocity-tension table.
        assert link["LinearSpring"] == "Yes" and link["LinearDamper"] == "Yes"
        assert link["DampingConstant"] == 0


def test_target_vertical_tension_sums_to_total(example):
    spec = ProjectInputSpec(**example)
    units = RiserLinksBuilder.tensioner_geometry(spec.riser.tensioners[0], spec.riser)
    vertical = sum(u["tension"] * (u["z"] - 12) / u["length"] for u in units)
    assert vertical == pytest.approx(1000.0)


def test_vessel_heading_rotates_vessel_points(example):
    data = copy.deepcopy(example)
    data["riser"]["vessel"]["orientation"] = [0, 0, 90]
    data["riser"]["lines"][0]["end_a"]["position"] = [10, 0, 12]
    data["riser"]["tensioners"][0]["start_angle"] = 0
    first = _links(data)[0][CONN][0]
    # Riser top at global (10, 0) is (0, -10) in axes of a vessel heading 90 deg.
    assert first[1] == pytest.approx(3.0, abs=1e-6)
    assert first[2] == pytest.approx(-10.0, abs=1e-6)


def test_damping_emits_linear_damper(example):
    data = copy.deepcopy(example)
    data["riser"]["tensioners"][0]["damping"] = 5
    link = _links(data)[0]
    assert link["LinearDamper"] == "Yes" and link["DampingConstant"] == 5


def test_spring_damper_link_data_names_match_native(example):
    data = copy.deepcopy(example)
    data["riser"]["links"] = [{
        "name": "Spring1", "link_type": "spring_damper",
        "connections": [
            {"object_name": "TLP", "x": 0, "y": 0, "z": 30},
            {"object_name": "TTR", "x": 0, "y": 0, "z": 0, "z_relative_to": "End A"},
        ],
        "unstretched_length": 5, "stiffness": 100,
    }]
    user_link = _links(data)[0]
    assert user_link["LinearSpring"] == "Yes" and user_link["LinearDamper"] == "Yes"
    assert user_link["DampingConstant"] == 0
    native = next(
        link for link in yaml.safe_load(NATIVE_LINKS.read_text(encoding="utf-8"))["Links"]
        # PyYAML (YAML 1.1) reads the native unquoted Yes as True.
        if link.get("LinkType") == "Spring/damper" and link.get("LinearSpring") in ("Yes", True)
    )
    keys = set(user_link) - {"LinkType"}
    assert keys <= set(native)
    tensioner_keys = set(_links(example)[0]) - {"LinkType"}
    assert tensioner_keys <= set(native)


def _yes_no(value):
    # PyYAML (YAML 1.1) reads the native unquoted Yes/No as booleans.
    if isinstance(value, bool):
        return "Yes" if value else "No"
    return value


def test_undamped_links_select_native_linear_damper(example):
    """Selector values, not only key names, match the native linear link.

    The native H03 linear spring/damper ("temp parallel") has no damping and
    is written LinearDamper Yes with DampingConstant 0. LinearDamper No selects
    a nonlinear damper defined by a velocity-tension table (Orcina help,
    Links: Data), which the generator does not emit.
    """
    native = next(
        link for link in yaml.safe_load(NATIVE_LINKS.read_text(encoding="utf-8"))["Links"]
        if link.get("Name") == "temp parallel"
    )
    want = {k: _yes_no(native[k]) for k in ("LinearSpring", "LinearDamper", "DampingConstant")}
    assert want == {"LinearSpring": "Yes", "LinearDamper": "Yes", "DampingConstant": 0}
    data = copy.deepcopy(example)
    data["riser"]["links"] = [{
        "name": "Spring1", "link_type": "spring_damper",
        "connections": [
            {"object_name": "TLP", "x": 0, "y": 0, "z": 30},
            {"object_name": "TTR", "x": 0, "y": 0, "z": 0, "z_relative_to": "End A"},
        ],
        "unstretched_length": 5, "stiffness": 100,
    }]
    for link in _links(data):
        assert {k: link.get(k) for k in want} == want, link["Name"]
        assert not any("Velocity" in key for key in link), link["Name"]


def test_attachment_between_nodes_rejected(example):
    """OrcaFlex connects a line child at the node nearest the arc length.

    Orcina help, Object connections. The example's first section has a 1 m
    target segment, so arc 0.4 m would attach at End A while the prestress
    was computed 0.4 m lower (923.9 kN instead of 1000 kN).
    """
    data = copy.deepcopy(example)
    data["riser"]["tensioners"][0]["arc_length"] = 0.4
    with pytest.raises(ValidationError, match="node"):
        ProjectInputSpec(**data)


def test_attachment_at_section_boundary_node(example):
    """Nonzero arc length at a section boundary, which is always a node."""
    data = copy.deepcopy(example)
    data["riser"]["tensioners"][0]["arc_length"] = 50
    spec = ProjectInputSpec(**data)
    units = RiserLinksBuilder.tensioner_geometry(spec.riser.tensioners[0], spec.riser)
    attach_z = 12 - 50
    for unit in units:
        assert unit["length"] == pytest.approx(math.hypot(3, 20 - attach_z))
    vertical = sum(u["tension"] * (u["z"] - attach_z) / u["length"] for u in units)
    assert vertical == pytest.approx(1000.0)
    for link in _links(data):
        assert link[CONN][1] == ["TTR", 0, 0, 50, "End A"]


@pytest.mark.parametrize("name", ["Tensioner_1", "tensioner_3", "TENSIONER_4"])
def test_generated_name_collision_rejected(example, name):
    """Expanded tensioner names collide with an explicit link, case-folded."""
    data = copy.deepcopy(example)
    data["riser"]["links"] = [{
        "name": name, "link_type": "tether",
        "connections": [
            {"object_name": "Anchored", "x": 0, "y": 0, "z": 0},
            {"object_name": "TTR", "x": 0, "y": 0, "z": 0, "z_relative_to": "End B"},
        ],
        "unstretched_length": 5, "stiffness": 100,
    }]
    with pytest.raises(ValidationError, match="Duplicate"):
        ProjectInputSpec(**data)


def test_generated_names_between_tensioners_rejected(example):
    data = copy.deepcopy(example)
    second = copy.deepcopy(data["riser"]["tensioners"][0])
    second["name"] = "Tensioner_1"  # emits Tensioner_1_1; first emits Tensioner_1
    second["count"] = 1
    data["riser"]["tensioners"].append(second)
    data["riser"]["tensioners"][0]["name"] = "tensioner_1"  # emits tensioner_1_1
    with pytest.raises(ValidationError, match="Duplicate"):
        ProjectInputSpec(**data)


def test_tensioner_requires_free_end_a(example):
    data = copy.deepcopy(example)
    data["riser"]["lines"][0]["end_a"] = {"type": "vessel", "name": "TLP", "position": [0, 0, 12]}
    with pytest.raises(ValidationError, match="must be 'free'"):
        ProjectInputSpec(**data)


def test_tensioner_unknown_line_rejected(example):
    data = copy.deepcopy(example)
    data["riser"]["tensioners"][0]["line"] = "Missing"
    with pytest.raises(ValidationError, match="unknown line"):
        ProjectInputSpec(**data)


def test_vessel_point_below_riser_top_rejected(example):
    data = copy.deepcopy(example)
    data["riser"]["tensioners"][0]["vessel_z"] = 10
    with pytest.raises(ValueError, match="must be above"):
        _links(data)


def test_too_soft_tensioner_rejected(example):
    data = copy.deepcopy(example)
    data["riser"]["tensioners"][0]["stiffness"] = 20  # 267 kN / 20 kN/m > 8.544 m
    with pytest.raises(ValueError, match="too low"):
        _links(data)


def test_example_matches_golden(example, tmp_path):
    out = tmp_path / "out"
    ModularModelGenerator.from_spec(ProjectInputSpec(**example)).generate(out)
    includes = out / "includes"
    golden_files = sorted(p.name for p in GOLDEN.glob("*.yml"))
    assert golden_files == sorted(p.name for p in includes.glob("*.yml"))
    for name in golden_files:
        got = yaml.safe_load((includes / name).read_text(encoding="utf-8"))
        want = yaml.safe_load((GOLDEN / name).read_text(encoding="utf-8"))
        assert got == want, name


def test_example_header_equilibrium_hand_check(example):
    """Recompute the example header's static estimate from the spec inputs.

    Effective-tension stretch of the riser balanced against the linearised
    tensioner vertical stiffness (axial plus geometric term). Seawater
    displacement applies only below the mean water level (global z = 0);
    the 12 m above it carries the dry weight of pipe and contents (Orcina
    help, Line theory: interaction with the sea surface). The 0.08 m rise
    of the top is not fed back into the wet length. Arithmetic of the
    header only; it is not a licensed statics result.
    """
    g = 9.80665
    data = ProjectInputSpec(**example)
    rho = data.environment.water.density
    spec = data.riser
    line_type, line = spec.line_types[0], spec.lines[0]
    tensioner = spec.tensioners[0]
    od, idia = line_type.outer_diameter, line_type.inner_diameter
    w_dry = (line_type.mass_per_length + line.contents.density * math.pi * idia**2 / 4) * g
    w_wet = w_dry - rho * math.pi * od**2 / 4 * g
    length = line.get_total_length()
    dry = line.end_a.position[2]  # top above the mean water level at z = 0
    wet = length - dry
    assert (dry, wet) == (12, 500)
    weight = w_dry * dry + w_wet * wet
    assert w_wet == pytest.approx(1.314, abs=0.001)
    assert w_dry == pytest.approx(1.903, abs=0.001)
    assert w_wet * wet == pytest.approx(656.9, abs=0.1)
    assert w_dry * dry == pytest.approx(22.8, abs=0.1)
    assert weight == pytest.approx(679.7, abs=0.1)

    dz = tensioner.vessel_z - line.end_a.position[2]
    link = math.hypot(tensioner.radius, dz)
    unit = tensioner.total_tension / tensioner.count * link / dz
    k_vertical = tensioner.count * (
        tensioner.stiffness * (dz / link) ** 2 + unit / link * (tensioner.radius / link) ** 2
    )
    assert k_vertical == pytest.approx(190.8, abs=0.1)
    k_riser = line_type.axial_stiffness / length
    assert k_riser == pytest.approx(7990, abs=1)
    # Rise d: riser stretch (L / EA) x (top tension - mean over the length of
    # the weight hanging above each point) equals d, with top tension
    # T0 - k_vertical * d. Dry part on top, wet part below.
    mean_above = (w_dry * dry**2 / 2 + w_dry * dry * wet + w_wet * wet**2 / 2) / length
    t0 = tensioner.total_tension
    rise = (t0 - mean_above) / (k_riser + k_vertical)
    top = t0 - k_vertical * rise
    assert rise == pytest.approx(0.080, abs=0.001)
    assert top == pytest.approx(984.7, abs=0.1)
    assert top - weight == pytest.approx(305.0, abs=0.1)
    header = EXAMPLE.read_text(encoding="utf-8").split("\nmetadata:")[0]
    for text in ("679.7 kN", "656.9 kN", "22.8 kN", "984.7 kN", "305.0 kN", "0.080 m"):
        assert text in header, text
    for stale in ("672.7", "311.9", "984.5"):
        assert stale not in header, stale
