"""S-lay vessel and draught references, without a native solver (#498)."""
from pathlib import Path

import pytest

from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.builders.vessel_builder import VesselBuilder
from digitalmodel.solvers.orcaflex.modular_generator.builders.vessel_type_builder import (
    VesselTypeBuilder,
)
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

SLAY = (Path(__file__).resolve().parents[5]
        / "docs/domains/orcaflex/pipeline/installation/s-lay/SB-SA/spec.yml")


@pytest.mark.parametrize("builder", [VesselBuilder, VesselTypeBuilder])
def test_floating_without_vessel_skips_builders(validated_spec, builder_context, builder):
    assert not builder(validated_spec, builder_context).should_generate()


def test_slay_vessel_uses_registered_type_and_supplied_pose(builder_context):
    spec = ModularModelGenerator(SLAY).spec
    # Distinct synthetic values expose swapped axes and default headings.
    vessel = spec.equipment.vessel
    vessel.orientation = [0, 0, 35]
    vessel.position = [1, 2, -3]
    spec.equipment.stinger = None
    types = VesselTypeBuilder(spec, builder_context)
    assert types.should_generate()
    item, = types.build()["VesselTypes"]
    assert item["Length"] == 130
    draught, = item["Draughts"]
    assert draught["CentreOfMass"] == [68.6, 0, 9.6]
    assert draught["DisplacementRAOs"] == {"RAOOrigin": [0, 0, 0]}
    builder_context.vessel_type_names = ["Registered type"]
    builder = VesselBuilder(spec, builder_context)
    assert builder.should_generate()
    ship, = builder.build()["Vessels"]
    assert ship["VesselType"] == "Registered type"
    assert ship["InitialPosition"] == [1, 2, -3]
    assert ship["InitialHeading"] == 35
    assert "Supports" not in ship
    assert builder.get_generated_entities()["main_vessel_name"] == ship["Name"]


def test_unwritten_rao_reference_is_refused():
    data = ModularModelGenerator(SLAY).spec.model_dump()
    data["equipment"]["vessel"]["properties"]["rao_reference"] = "unused.yml"
    with pytest.raises(ValueError, match="rao_reference"):
        ProjectInputSpec.model_validate(data)
