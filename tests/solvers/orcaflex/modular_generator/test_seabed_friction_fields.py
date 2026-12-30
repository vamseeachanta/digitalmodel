"""Seabed friction is a schema input, not a hard-coded value (#3989).

Riser line types emitted SeabedLateralFrictionCoefficient 0.5 and mooring
line types 1.0 (chain), 0.5 (wire) and 0.3 (polyester) with no way to change
them. Optional fields now carry the value; the defaults reproduce the former
output so existing models are unchanged.
"""

from __future__ import annotations

import pytest
import yaml

from digitalmodel.solvers.orcaflex.modular_generator.builders.context import BuilderContext
from digitalmodel.solvers.orcaflex.modular_generator.builders.riser_linetype_builder import (
    RiserLineTypeBuilder,
)
from digitalmodel.solvers.orcaflex.modular_generator.routers.mooring_router import MooringRouter
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec
from digitalmodel.solvers.orcaflex.modular_generator.schema.mooring import (
    MooringSegment,
    MooringSegmentType,
)


def _riser_spec(**line_type_extra) -> ProjectInputSpec:
    line_type = {
        "name": "lt", "outer_diameter": 0.3, "inner_diameter": 0.2,
        "mass_per_length": 0.1, "bending_stiffness": 100, "axial_stiffness": 5e5,
        **line_type_extra,
    }
    return ProjectInputSpec(**{
        "metadata": {"name": "r", "description": "r", "structure": "riser",
                     "operation": "production", "project": "T"},
        "environment": {"water": {"depth": 100}, "seabed": {"stiffness": {"normal": 100, "shear": 100}}},
        "riser": {
            "vessel": {"name": "V"},
            "line_types": [line_type],
            "lines": [{
                "name": "L",
                "end_a": {"type": "vessel", "name": "V", "position": [0, 0, -5]},
                "end_b": {"type": "anchor", "position": [100, 0, 0]},
                "sections": [{"line_type": "lt", "length": 150, "segment_length": 5}],
            }],
        },
    })


def _riser_line_type(**extra) -> dict:
    spec = _riser_spec(**extra)
    return RiserLineTypeBuilder(spec, BuilderContext()).build()["LineTypes"][0]


@pytest.mark.parametrize("field", ["seabed_lateral_friction", "seabed_axial_friction"])
@pytest.mark.parametrize("switch", ["yes", "off"])
def test_riser_friction_rejects_yaml_switches(field, switch):
    with pytest.raises(ValueError, match=field):
        _riser_spec(**yaml.safe_load(f"{field}: {switch}"))
    assert getattr(_riser_spec(**{field: 0}).riser.line_types[0], field) == 0.0


@pytest.mark.parametrize("value", [-0.1, float("nan"), float("inf"), True])
def test_mooring_friction_edit_rejected(value):
    from digitalmodel.solvers.orcaflex.modular_generator.schema.mooring import MooringSystem

    system = MooringSystem(lines=[{
        "name": "L1",
        "segments": [{"type": "chain", "diameter": 0.076, "length": 900, "grade": "R3"}],
        "anchor": {"type": "anchor", "position": [800, 0, -200]},
        "fairlead": {"type": "fairlead", "position": [40, 0, -10], "vessel": "V"},
    }])
    system.lines[0].segments[0].seabed_lateral_friction = value
    with pytest.raises(ValueError, match="seabed_lateral_friction"):
        MooringRouter().route(system)


def test_mooring_friction_null_keeps_material_default():
    segment = MooringSegment(
        type="chain", grade="R3", diameter=0.076, length=900, seabed_lateral_friction=None
    )
    assert segment.seabed_lateral_friction is None


def test_riser_friction_default_unchanged():
    lt = _riser_line_type()
    assert lt["SeabedLateralFrictionCoefficient"] == 0.5
    assert lt["SeabedAxialFrictionCoefficient"] is None


def test_riser_friction_from_schema():
    lt = _riser_line_type(seabed_lateral_friction=0.8, seabed_axial_friction=0.4)
    assert lt["SeabedLateralFrictionCoefficient"] == 0.8
    assert lt["SeabedAxialFrictionCoefficient"] == 0.4


def test_riser_drag_table_name_and_number_share_layout():
    assert _riser_line_type(drag_coefficient="Generic Drag")["Cd"] == ["Generic Drag", None, 0.008]
    assert _riser_line_type(drag_coefficient=1.1)["Cd"] == [1.1, None, 0.008]


@pytest.mark.parametrize(
    ("seg_type", "extra", "default"),
    [
        (MooringSegmentType.CHAIN, {"grade": "R3"}, 1.0),
        (MooringSegmentType.WIRE_ROPE, {}, 0.5),
        (MooringSegmentType.POLYESTER, {}, 0.3),
    ],
)
def test_mooring_friction_default_and_override(seg_type, extra, default):
    seg = MooringSegment(type=seg_type, diameter=0.08, length=100, **extra)
    lt = MooringRouter()._segment_to_linetype(seg)
    assert lt["properties"]["SeabedLateralFrictionCoefficient"] == default
    seg = MooringSegment(type=seg_type, diameter=0.08, length=100,
                         seabed_lateral_friction=0.7, **extra)
    lt = MooringRouter()._segment_to_linetype(seg)
    assert lt["properties"]["SeabedLateralFrictionCoefficient"] == 0.7


def test_mooring_friction_override_is_not_merged_by_line_type_name():
    """Two legs of the same chain with different friction keep both values.

    Line types are de-duplicated by name; an override must not be dropped
    because another leg already defined a line type of the same size and grade.
    """
    from digitalmodel.solvers.orcaflex.modular_generator.schema.mooring import MooringSystem

    def leg(name, **seg_extra):
        return {
            "name": name,
            "segments": [{"type": "chain", "diameter": 0.076, "length": 900,
                          "grade": "R3", **seg_extra}],
            "anchor": {"type": "anchor", "position": [800, 0, -200]},
            "fairlead": {"type": "fairlead", "position": [40, 0, -10], "vessel": "V"},
        }

    out = MooringRouter().route(MooringSystem(lines=[
        leg("Default"), leg("Override", seabed_lateral_friction=0.7), leg("Again"),
    ]))
    friction = {lt["name"]: lt["properties"]["SeabedLateralFrictionCoefficient"]
                for lt in out["line_types"]}
    assert len(friction) == 2
    for line in out["lines"]:
        (row,) = line["properties"]["LineType, Length, NumberOfSegments"]
        expected = 0.7 if line["name"] == "Override" else 1.0
        assert friction[row[0]] == expected


@pytest.mark.parametrize("order", ["forward", "reversed"])
def test_mooring_nearby_friction_overrides_keep_distinct_line_types(order):
    """Overrides that differ below six significant digits are not merged.

    The authored values 0.7000001 and 0.7000002 are the expected outputs;
    each leg must reference the line type carrying its own value, whichever
    leg is routed first.
    """
    from digitalmodel.solvers.orcaflex.modular_generator.schema.mooring import MooringSystem

    def leg(name, mu):
        return {
            "name": name,
            "segments": [{"type": "chain", "diameter": 0.076, "length": 900,
                          "grade": "R3", "seabed_lateral_friction": mu}],
            "anchor": {"type": "anchor", "position": [800, 0, -200]},
            "fairlead": {"type": "fairlead", "position": [40, 0, -10], "vessel": "V"},
        }

    authored = {"A": 0.7000001, "B": 0.7000002}
    names = list(authored) if order == "forward" else list(reversed(authored))
    out = MooringRouter().route(MooringSystem(lines=[leg(n, authored[n]) for n in names]))
    friction = {lt["name"]: lt["properties"]["SeabedLateralFrictionCoefficient"]
                for lt in out["line_types"]}
    assert len(friction) == 2
    for line in out["lines"]:
        (row,) = line["properties"]["LineType, Length, NumberOfSegments"]
        assert friction[row[0]] == authored[line["name"]]


# Riser-plus-generic fallback route (the supported conversion path). The
# fixture and YAML helper are shared with the conversion contract tests.
from tests.solvers.orcaflex.test_spec_upgrader_v2 import (  # noqa: E402
    generated_mapping,
    single_riser,  # noqa: F401  (pytest fixture)
)
from digitalmodel.solvers.orcaflex.spec_upgrader import (  # noqa: E402
    DetectedModelType,
    upgrade_spec,
)

_LATERAL = "SeabedLateralFrictionCoefficient"
_AXIAL = "SeabedAxialFrictionCoefficient"


def _fallback_line_type(spec, tmp_path, name):
    objects = generated_mapping(spec, tmp_path / name)["includes/20_generic_objects.yml"]
    (line_type,) = objects["LineTypes"]
    return line_type


def test_fallback_route_emits_authored_typed_friction(single_riser, tmp_path):
    """Typed friction edits reach YAML on the riser-plus-generic route.

    The fallback carries 0.5/0.2; the authored typed values 0.8/0.4 are the
    expected output.
    """
    single_riser["generic"]["line_types"][0]["properties"].update({_LATERAL: 0.5, _AXIAL: 0.2})
    upgraded = upgrade_spec(single_riser, DetectedModelType.RISER)
    upgraded["riser"]["line_types"][0].update(
        seabed_lateral_friction=0.8, seabed_axial_friction=0.4)
    line_type = _fallback_line_type(upgraded, tmp_path, "authored")
    assert (line_type[_LATERAL], line_type[_AXIAL]) == (0.8, 0.4)


def test_fallback_route_unset_friction_keeps_fallback_and_adds_no_default(single_riser, tmp_path):
    """Unset typed friction leaves native values alone and injects no default."""
    upgraded = upgrade_spec(single_riser, DetectedModelType.RISER)
    typed = upgraded["riser"]["line_types"][0]
    assert "seabed_lateral_friction" not in typed
    assert "seabed_axial_friction" not in typed
    line_type = _fallback_line_type(upgraded, tmp_path, "absent")
    assert _LATERAL not in line_type and _AXIAL not in line_type

    upgraded["generic"]["line_types"][0]["properties"].update({_LATERAL: 0.9, _AXIAL: 0.3})
    line_type = _fallback_line_type(upgraded, tmp_path, "native")
    assert (line_type[_LATERAL], line_type[_AXIAL]) == (0.9, 0.3)


def test_fallback_route_round_trip_preserves_native_friction(single_riser, tmp_path):
    """Upgrading a native riser with friction 0.9/null leaves the YAML unchanged."""
    single_riser["generic"]["line_types"][0]["properties"].update({_LATERAL: 0.9, _AXIAL: None})
    before = generated_mapping(single_riser, tmp_path / "before")
    upgraded = upgrade_spec(single_riser, DetectedModelType.RISER)
    assert upgraded["riser"]["line_types"][0]["seabed_lateral_friction"] == 0.9
    assert generated_mapping(upgraded, tmp_path / "after") == before


def test_uncited_friction_defaults_are_recorded_as_unqualified():
    """The standards document records each emitted default and its status.

    Tripwire: a changed default must also change the documented record.
    """
    from pathlib import Path

    doc = (Path(__file__).resolve().parents[4]
           / "docs/domains/orcaflex/generator-standards.md").read_text(encoding="utf-8")
    section = doc.split("## Uncited seabed friction defaults", 1)[1].split("\n## ", 1)[0]
    assert "unqualified for design use" in section
    rows = {line.split("|")[1].strip(): line.split("|")[2].strip()
            for line in section.splitlines() if line.startswith("| `")}
    lateral = _riser_line_type()["SeabedLateralFrictionCoefficient"]
    assert any(k.startswith("`RiserLineType.seabed_lateral_friction`") and v == f"{lateral:g}"
               for k, v in rows.items())
    for seg_type, extra, label in [
        (MooringSegmentType.CHAIN, {"grade": "R3"}, "chain"),
        (MooringSegmentType.WIRE_ROPE, {}, "wire rope"),
        (MooringSegmentType.POLYESTER, {}, "polyester"),
    ]:
        seg = MooringSegment(type=seg_type, diameter=0.08, length=100, **extra)
        default = MooringRouter()._segment_to_linetype(seg)["properties"][
            "SeabedLateralFrictionCoefficient"]
        assert any(k.startswith("`MooringRouter._friction` default") and label in k
                   and v == f"{default:.1f}" for k, v in rows.items()), label


# Campaign sweeps must not turn unset typed friction into authored defaults.
# A riser-plus-generic spec upgraded before friction became a typed field keeps
# its native friction in the generic fallback (simulated below by moving the
# values back to the fallback after upgrade). The authored native 0.9/0.3 are
# the expected outputs after an unrelated water-depth sweep; with no native
# keys, the expected output carries no friction keys at all.


def _campaign_line_type(upgraded, tmp_path, spec_only):
    from digitalmodel.solvers.orcaflex.modular_generator.schema.campaign import (
        CampaignGenerator,
    )

    campaign = {
        "base": upgraded,
        "campaign": {"sweeps": [{"parameter": "environment.water.depth",
                                 "values": [180], "alias": "wd"}]},
        "output_naming": "{base_name}_wd{wd}",
    }
    campaign_file = tmp_path / "campaign.yml"
    campaign_file.write_text(yaml.safe_dump(campaign, sort_keys=False), encoding="utf-8")
    out = tmp_path / "out"
    result = CampaignGenerator(campaign_file).generate(out, spec_only=spec_only)
    assert result.errors == [] and result.run_count == 1
    (run_dir,) = result.run_dirs
    if spec_only:
        spec = yaml.safe_load((run_dir / "spec.yml").read_text(encoding="utf-8"))
        assert spec["environment"]["water"]["depth"] == 180
        return _fallback_line_type(spec, tmp_path, "from_spec_yml")
    objects = yaml.safe_load(
        (run_dir / "includes" / "20_generic_objects.yml").read_text(encoding="utf-8"))
    (line_type,) = objects["LineTypes"]
    return line_type


def _upgraded_with_fallback_friction(single_riser, friction):
    upgraded = upgrade_spec(single_riser, DetectedModelType.RISER)
    typed = upgraded["riser"]["line_types"][0]
    assert "seabed_lateral_friction" not in typed
    assert "seabed_axial_friction" not in typed
    upgraded["generic"]["line_types"][0]["properties"].update(friction)
    return upgraded


@pytest.mark.parametrize("spec_only", [False, True], ids=["generated", "spec_yml"])
def test_campaign_sweep_keeps_retained_native_friction(single_riser, tmp_path, spec_only):
    upgraded = _upgraded_with_fallback_friction(single_riser, {_LATERAL: 0.9, _AXIAL: 0.3})
    line_type = _campaign_line_type(upgraded, tmp_path, spec_only)
    assert (line_type[_LATERAL], line_type[_AXIAL]) == (0.9, 0.3)


@pytest.mark.parametrize("spec_only", [False, True], ids=["generated", "spec_yml"])
def test_campaign_sweep_adds_no_friction_default(single_riser, tmp_path, spec_only):
    upgraded = _upgraded_with_fallback_friction(single_riser, {})
    line_type = _campaign_line_type(upgraded, tmp_path, spec_only)
    assert _LATERAL not in line_type and _AXIAL not in line_type


def test_campaign_sweep_still_applies_authored_friction(single_riser, tmp_path):
    """Provenance is kept, not frozen: authored typed friction still wins."""
    upgraded = _upgraded_with_fallback_friction(single_riser, {_LATERAL: 0.9, _AXIAL: 0.3})
    upgraded["riser"]["line_types"][0].update(
        seabed_lateral_friction=0.8, seabed_axial_friction=0.4)
    line_type = _campaign_line_type(upgraded, tmp_path, spec_only=False)
    assert (line_type[_LATERAL], line_type[_AXIAL]) == (0.8, 0.4)
