"""Smaller #4954 items left after #5197, #5353 and #5361 (PRO-130).

Stinger roller supports and firing-line supports share one lateral position,
regeneration removes stale generator include files, and the post-check refuses
a support that names an undefined support type. Synthetic and committed specs
only; no OrcaFlex licence.
"""

from __future__ import annotations

from pathlib import Path

import pytest
import yaml

from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.builders.context import BuilderContext
from digitalmodel.solvers.orcaflex.modular_generator.builders.registry import BuilderRegistry
from digitalmodel.solvers.orcaflex.modular_generator.builders.vessel_builder import VesselBuilder
from digitalmodel.solvers.orcaflex.modular_generator.post_validator import (
    PostGenerationValidator,
)
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec
from digitalmodel.solvers.orcaflex.modular_generator.schema.equipment import SupportTypeGeometry

ROOT = Path(__file__).resolve().parents[4]
SB_SA = ROOT / "docs/domains/orcaflex/pipeline/installation/s-lay/SB-SA/spec.yml"


def _sb_sa() -> dict:
    """The committed SB-SA spec with a tension below its 490 kN capacity."""
    data = yaml.safe_load(SB_SA.read_text(encoding="utf-8"))
    data["equipment"]["tensioner"]["tension_value"] = 400.0
    return data


# ------------------------------------------------------- stinger roller y
def test_stinger_rollers_and_firing_line_share_the_stinger_origin_y():
    """Main wrote y = 0 for stinger rollers and y = origin y for firing-line
    supports; with an origin at y = 2.5 m the two sets of supports were 2.5 m
    apart laterally. Both now sit at the stinger origin y = 2.5 m.

    The arc of the stinger lies in the vertical plane through its origin: the
    roller x and z come from the origin, so its y does too.
    """
    data = _sb_sa()
    stinger = data["equipment"]["stinger"]
    stinger["origin_position"] = [-30, 2.5, 7]
    stinger["firing_line_length"] = 10
    stinger["rollers"] = [{"arc_length": 10.0}, {"arc_length": 30.0}]
    spec = ProjectInputSpec(**data)

    supports = VesselBuilder(spec, BuilderContext()).build()["Vessels"][0]["Supports"]

    # Two firing-line supports (10 m / 5 m spacing) and two stinger rollers.
    assert len(supports) == 4
    assert [s["SupportPosition"][1] for s in supports] == [2.5, 2.5, 2.5, 2.5]


def test_stinger_roller_position_hand_value():
    """Roller at arc 10 m on a 150 m radius from origin (-30, 2.5, 7):
    theta = 10/150 rad; x = -30 - 150 sin(theta) = -39.993 m,
    z = 7 - 150 (1 - cos(theta)) = 6.667 m."""
    data = _sb_sa()
    data["equipment"]["stinger"]["origin_position"] = [-30, 2.5, 7]
    data["equipment"]["stinger"]["rollers"] = [{"arc_length": 10.0}]
    spec = ProjectInputSpec(**data)

    (support,) = VesselBuilder(spec, BuilderContext()).build()["Vessels"][0]["Supports"]

    assert support["SupportPosition"] == [-39.993, 2.5, 6.667]


# ------------------------------------------------ stale include files
def _generate(spec_dict: dict, out: Path, tmp_path: Path) -> None:
    spec_file = tmp_path / "spec.yml"
    spec_file.write_text(yaml.safe_dump(spec_dict, sort_keys=False), encoding="utf-8")
    ModularModelGenerator(spec_file).generate(out)


def test_regeneration_removes_stale_generator_includes(tmp_path):
    """Main copied the new files over the old folder and left an include file
    that the new spec no longer generates. It is now removed; a file whose
    name the generator never writes is kept."""
    fresh = tmp_path / "fresh"
    _generate(_sb_sa(), fresh, tmp_path)
    generated = {p.name for p in (fresh / "includes").iterdir()}
    stale_name = next(
        name for name in BuilderRegistry.get_include_order() if name not in generated
    )

    out = tmp_path / "out"
    (out / "includes").mkdir(parents=True)
    stale = out / "includes" / stale_name
    stale.write_text("Lines: []\n", encoding="utf-8")
    user_file = out / "includes" / "user_notes.yml"
    user_file.write_text("note: kept\n", encoding="utf-8")

    _generate(_sb_sa(), out, tmp_path)

    assert not stale.exists()
    assert user_file.exists()
    assert {p.name for p in (out / "includes").iterdir()} == generated | {"user_notes.yml"}


# ------------------------------------------- support type references
@pytest.mark.parametrize("method", ["generate", "generate_with_overrides"])
def test_in_place_duplicate_support_is_refused(tmp_path, method):
    data = _sb_sa()
    data["equipment"]["stinger"]["rollers"] = [{"arc_length": 10, "support_type": "Roller A"}]
    data["equipment"]["support_types"] = [
        {"name": "Roller A", "geometry": "Flat", "diameter": 0.4, "flat_length": 2}
    ]
    spec = ProjectInputSpec(**data)
    generator = ModularModelGenerator.from_spec(spec)
    spec.equipment.support_types.append(
        SupportTypeGeometry(name="roller a", geometry="Flat", diameter=0.2, flat_length=2)
    )
    output = tmp_path / "out"
    with pytest.raises(ValueError, match="support_types names must be unique"):
        getattr(generator, method)(output)
    assert not (output / "includes/13_supports.yml").exists()


def _files(support_type: str) -> dict:
    return {
        "13_supports.yml": {"SupportTypes": [{"Name": "Support type2"}]},
        "14_vessels.yml": {
            "Vessels": [{
                "Name": "VesselA",
                "Supports": [{"SupportType": support_type, "SupportPosition": [0, 0, 0]}],
            }],
        },
    }


def test_post_check_refuses_an_undefined_support_type():
    """Main checked line types, vessels, winches and connections, not the
    support type a support names; a model with a missing support type passed."""
    findings = PostGenerationValidator().validate_data(_files("Roller type X"))

    errors = [f for f in findings if f.level == "error" and f.category == "reference"]
    assert len(errors) == 1
    assert "Roller type X" in errors[0].message
    assert errors[0].object_name == "VesselA"


def test_post_check_accepts_a_defined_support_type_in_any_case():
    findings = PostGenerationValidator().validate_data(_files("support TYPE2"))
    assert [f for f in findings if f.level == "error"] == []


def test_post_check_reads_mapping_style_support_types():
    """Review note on #5473: SupportTypes in OrcaFlex's name-keyed form
    (``New: <name>`` then ``<name>: {...}``, as in the route A stern-chute
    model) defines the type; a vessel that names it is not an error."""
    files = _files("Chute SupportType")
    files["13_supports.yml"] = {
        "SupportTypes": {
            "New": "Chute SupportType",
            "Chute SupportType": {"Geometry": "U shaped", "Diameter": 0.1},
        },
    }
    findings = PostGenerationValidator().validate_data(files)
    assert [f for f in findings if f.level == "error"] == []

    files["14_vessels.yml"]["Vessels"][0]["Supports"][0]["SupportType"] = "Other"
    findings = PostGenerationValidator().validate_data(files)
    errors = [f for f in findings if f.level == "error" and f.category == "reference"]
    assert [e.object_name for e in errors] == ["VesselA"]


def test_post_check_reads_support_type_from_a_table_header():
    files = _files("Support type2")
    files["15_buoys.yml"] = {
        "6DBuoys": [{
            "Name": "Roller_1",
            "SupportType, SupportCoordinateSystem, SupportPosition": [
                ["Missing type", "Coordinate system1", [0, 0, 0]],
            ],
        }],
    }
    findings = PostGenerationValidator().validate_data(files)
    errors = [f for f in findings if f.level == "error" and f.category == "reference"]
    assert [e.object_name for e in errors] == ["Roller_1"]


@pytest.mark.parametrize("name", ["SB-SA"])
def test_committed_slay_spec_has_no_support_type_finding(name, tmp_path):
    """The committed S-lay example generates without a support type error."""
    out = tmp_path / name
    _generate(_sb_sa(), out, tmp_path)
    findings = PostGenerationValidator().validate_directory(out / "includes")
    assert [f for f in findings if "SupportType" in f.message] == []
