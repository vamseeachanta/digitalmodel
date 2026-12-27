"""F07 extraction and synthetic variants of its SI fields."""

from pathlib import Path

import pytest

from digitalmodel.marine_ops.installation import lift_structure_cases as lift


@pytest.fixture
def source(monkeypatch):
    path = Path(__file__).parents[3] / (
        "docs/domains/orcaflex/examples/modular/F07/F07 Suction anchor lowering"
    )
    data = {k: lift._include(path, k)
            for k in ("01_general.yml", "03_environment.yml", "08_buoys.yml")}
    monkeypatch.setattr(lift, "_include", lambda _, k: data[k])
    return data["08_buoys.yml"]["6DBuoys"], data["03_environment.yml"]["Environment"]


def test_current_rotation(source):
    _, env = source
    env["RefCurrentDirection"] = 10
    profile = [[0, 1, 0], [100, 1, 90]]
    env["CurrentDepth, CurrentFactor, CurrentRotation"] = profile
    with pytest.raises(ValueError, match="uniform"):
        lift.extract_row(".", "Suction anchor")
    profile[0][2] = 90
    row = lift.extract_row(".", "Suction anchor")
    assert row["source_environment"]["current"]["direction_deg"] == 100


@pytest.mark.parametrize("field", ["HydrodynamicMass", "FluidAccelerationForceCoefficient"])
def test_child_defaults(source, field):
    buoys, _ = source
    child = next(b for b in buoys if b["Connection"] == "Suction anchor")
    child.update(Volume=1, AddedMassCoefficient=[1]*3)
    child[field] = [None]*3
    row = lift.extract_row(".", "Suction anchor")["child_buoys"][0]
    if field == "HydrodynamicMass":
        assert row["hydrodynamic_mass_kg"] == [1025]*3
    else:
        assert row["fluid_acceleration_force_coefficient"] == [2]*3


def test_no_axial_area(source):
    buoys, _ = source
    parent = next(b for b in buoys if b["Name"] == "Suction anchor")
    for cylinder in parent["Cylinders"]:
        cylinder["CylinderAxialDragArea"] = 0
    row = lift.extract_row(".", "Suction anchor")
    assert lift.drag_force_n(row, [0, 0, 2])[2] == 0


def test_boolean_mass(source):
    buoys, _ = source
    next(b for b in buoys if b["Name"] == "Suction anchor")["Mass"] = True
    with pytest.raises((TypeError, ValueError), match="Mass"):
        lift.extract_row(".", "Suction anchor")
